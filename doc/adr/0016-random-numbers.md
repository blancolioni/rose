# 16. Random numbers: an interface and a persistent service

- **Status:** Accepted
- **Date:** 2026-10-29
- **Amended by:** #1870, before it was accepted (2026-12-25): `random` is an installed persistent driver that an update can replace, not a boot module (section 6); the interfaces are in a group, `Entropy`, with a role, `Entropy.Random_Service` (ADR 0034; sections 1 and 7); a client waits with a signal cap, and the reseed timer is signalled, so neither is lost (#1073; sections 3 and 5); the pool hash is HMAC-SHA-256, not BLAKE2s (section 2); the feeds are `ata`, `virtio_net` and `input`, with `ata` given its cap at every boot (sections 4 and 6); a machine without `RDRAND` is seeded by the timing feeds, with a measured limit and a fallback (section 4); the processor's generator is credited unless the kernel's command line says not to; the open questions are answered (section 8), and the tests' processors are chosen (section 9); by #1875 (2026-12-25): `ata` keeps its timings and `random` takes them, so `ata` never calls a persistent process, `e1000` is a feed, the feeds send in batches of 16, the install's flag is `requires_entropy`, `Entropy.Sink` is a role, `Entropy.Sink_Service`, and the measurement is recorded (sections 4 and 6); by #2228 (2026-12-26): a user binds another generator with petal's `with`, and `fixed_random` is the tests' fixed one (section 7)
- **Related:** #476 (the tracking issue), #1870 (this amendment), #2231 (the jitter source), #1871 to #1877 (the pieces), #455 (`Rose.Random`), #1260 (`-cpu max` in the hand-run scripts), [ADR 0001](0001-capability-revocation.md) (capability revocation), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed commands), [ADR 0004](0004-restore-notification.md) (restore notification), [ADR 0006](0006-signals.md) (signals), [ADR 0007](0007-networking.md) (networking), [ADR 0011](0011-end-of-file-at-the-console.md) (end of file), [ADR 0012](0012-argument-modes-writable-interfaces-and-transactions.md) (argument modes), [ADR 0013](0013-typed-streams.md) (typed streams), [ADR 0020](0020-clock.md) (the clock), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0034](0034-interface-packages.md) (interface packages), [ADR 0071](0071-tls-1-3.md) (TLS 1.3), [ADR 0080](0080-boot-server-endpoints-across-a-restore.md) (boot servers across a restore), #42 (SPARK)

## Context

Rose has nothing that produces random numbers good enough for secrets. The first things that need them are TLS (key shares and nonces, ADR 0071), the network (initial sequence numbers and DNS query ids, ADR 0007), and later the encrypted checkpoints of ADR 0019. Tests want a generator that they can replace with a fixed one.

### What exists today

- **`Rose.Random`** (#455) fills a buffer from `RDRAND` if `CPUID` reports it, and from the timestamp counter, mixed, if not. It needs no cap. It is good enough for salts and for `net` and `dns` (ADR 0007, section 9, as amended by #1260), and says that it is not good enough for secrets. `rdtsc` runs in user mode.
- **QEMU's default processor has no `RDRAND`.** The test scripts keep it (#1260). Only the hand-run `qemu/init-qemu.*` and `continue-qemu.*` scripts pass `-cpu max`.
- **`Rose.Crypto`** has SHA-256, HMAC-SHA-256 and PBKDF2. ChaCha20 is coming for TLS (#1856), and its core is #1871.
- **Persistent processes.** A checkpoint holds a persistent process's memory and caps, and restore brings it back as it was (ADR 0004). A process that has to know it was restored implements `Processes.Restorable`, and the kernel sends it `Restored` before anything else it receives.
- **Installed drivers.** The install launches the persistent drivers in the order of `install.list`, each with the caps that its `.driver` file asks for, and an update replaces one by handing its state to the new version (ADR 0032). `clock` is one (ADR 0020).
- **Boot servers** such as `ata` and `timer` start afresh at every boot, and aren't saved (ADR 0080).
- **Signals.** A signal cap sets one of its holder's bits, and the bit is kept until the holder next receives (ADR 0006). `Time.Timer.Set_Timer` with a signal cap is never lost (#1073).
- **Caps are the only access.** A process can use a server only if it holds a cap to it, and a command gets its caps from its declaration (ADR 0002). There are no device files and no global names.
- **Operations fail by raising** (idle#60).

### What Linux does

`/dev/random` and `/dev/urandom` are two names for one generator on a modern kernel. It collects timings and device data in a pool, credits an estimate of the entropy that it holds, and seeds a ChaCha20 generator from the pool. A read blocks only until the generator has been seeded once. `getrandom(2)` is the same thing without a file, and writing to the device mixes data in without credit. A privileged ioctl (`RNDADDENTROPY`) mixes and credits. `RDRAND` and `RDSEED` are trusted by default, and `random.trust_cpu=off` turns that off. A virtual machine that is cloned or restored from a snapshot is told by a generation id so that it can reseed.

### The problem that is particular to Rose

Every unclean reboot in Rose is a restore of a snapshot. A generator whose key is in a checkpointed process goes back to the key that it had at the last checkpoint, and then produces again the bytes that it produced after that checkpoint. The processes that saw those bytes are rolled back with it, but the network isn't. A nonce, a sequence number or a key that left the machine would be used again.

The same applies to anything that is on the disk before the system runs: the install image boots the same way every time, and a copy of a disk starts two machines in the same state. A random service that treated its saved state as entropy would give them the same output.

### Constraints

- **Not a kernel service.** The kernel holds mechanism, and it has no policy for pools and credit (see Alternatives).
- **No heap, no generics.** The primitives have to build for both targets (ADR 0002, section 10). The ones below need neither.
- **Callers can be wrong about entropy.** A driver can claim more than it has.
- **The path without `RDRAND` must be tested.** Much of the hardware that Rose targets has no `RDRAND`, and the tests run on a processor that has none.

## Decision

### 1. Three interfaces, three kinds of authority

Reading, mixing and crediting are different rights, so they are different caps. They are a new group, `Entropy` (ADR 0034), with a role for commands.

```ada
interface Entropy.Random : Streams.Reader is

   --  An endless stream of cryptographically secure bytes.
   --  Read fills the whole buffer, up to 4096 bytes, and never returns
   --  empty: an empty read means the end of a stream (ADR 0011), and
   --  this one has none.  It raises Not_Seeded until the generator has
   --  been seeded (section 3), and never waits.

   function Is_Seeded return Boolean;

   --  Invoke Cap once the generator is seeded: at once, if it is
   --  seeded already.  Cap should be a signal cap for one of the
   --  caller's own bits, so that the notice is never lost.

   procedure Notify_Seeded (Cap : Capability);

end Entropy.Random;

role Entropy.Random_Service : Entropy.Random;

interface Entropy.Sink is

   --  Mixes data into the pool, without credit.  A caller can't make the
   --  output worse with it, so any process may hold a cap to this.

   procedure Add (Data : Stream_Element_Array);

end Entropy.Sink;

interface Entropy.Source : Entropy.Sink is

   --  For a driver that sees events that an outsider can't predict.
   --  Bits is the claim, and the service clamps it (section 4).

   procedure Add_Credited
     (Data : Stream_Element_Array;
      Bits : Word);

end Entropy.Source;
```

- **There is no ambient generator.** A process reads random bytes only if it was given an `Entropy.Random` cap. A job's membrane can revoke or limit it (ADR 0001).
- **`Not_Seeded` is an exception,** raised the way any failable operation raises (idle#60).
- **`Read` gives at most 4096 bytes a call.** `Rose.Random` loops for more (section 7).
- **`Entropy.Random` is a `Streams.Reader`,** so it can be a command's standard input, and a pipe or a tool that reads a stream can take it.

### 2. The generator and the pool

- **The pool is an HMAC-SHA-256 accumulator** and a credit counter in bits, saturating at 256. The pool's state is a 32-byte digest. Each `Add` replaces it with HMAC-SHA-256, keyed by the digest, of the source's identity, a counter, the length, the data and the timestamp counter. HMAC-SHA-256 is already in `Rose.Crypto`, and TLS needs SHA-2 anyway, so the service adds no hash of its own.
- **The generator is ChaCha20** (RFC 8439), with a 256-bit key, and a generation number. Its core (#1871) is shared with TLS's ChaCha20-Poly1305 (#1856).
- **Each `Read` erases its key.** The first 32 bytes of the keystream become the next key, and the bytes after them are the output. A later look at the service's memory, or at a checkpoint, doesn't give back what was returned before it.
- **A reseed** replaces the key with HMAC-SHA-256, keyed by the old key, of the pool's digest and the generation number, then resets the pool and its credit.
- **No state outside the service.** There is no seed file. A checkpoint holds the service's memory, as it holds any process's.

### 3. Seeded and unseeded

- **The service starts unseeded.** It becomes seeded when it reseeds with 256 or more bits of credit, and then invokes every cap given to `Notify_Seeded`.
- **Seeded means unpredictable,** not unique. The service never returns the same bytes twice, seeded or not (the key changes on every `Read`), but until it is seeded it doesn't claim that an outsider couldn't predict them, so it doesn't serve them.
- **While it is unseeded, it checks the credit after each credited `Add`,** and reseeds as soon as the credit reaches 256 bits.
- **After it is seeded, it reseeds from the pool on a schedule,** whatever the credit, because more input can't hurt. The first reseed is one second after the first seed, and each interval after it is twice the one before, up to 60 seconds, and then every 60 seconds. The service sets each with `Time.Timer.Set_Timer` and a signal cap for one of its own bits, so an expiry is never lost.
- **A client that has to wait** gives `Notify_Seeded` a signal cap for one of its own bits, and tries again when the bit is set. The service doesn't hold a request, because it is single threaded.

### 4. Sources and credit

- **The service uses the processor's generator directly** when it has one: `RDSEED` or `RDRAND`, if `CPUID` reports it. User mode can execute these, so the service needs no cap for them. What it reads is mixed in and credited in full, as Linux does by default. With the word `distrust-cpu-random` on the kernel's command line, it is mixed in and not credited, and the service waits for the timing feeds. The service reads the command line itself, when it starts and in `Restored` (section 6).
- **A driver holds an `Entropy.Source` cap** if it sees events that an outsider can't predict. There are three such feeds: `virtio_net` and `e1000` (at each of the card's interrupts) and `input` (at each key and mouse event, from PS/2 and USB alike). Each feed adds the timestamp counter's low 32 bits at the event, 16 events at a time, with a credit of one bit for each event (`Rose.Entropy_Feeds`). Each source's cap identifier names it, so a driver can't pass itself off as another and a cap can be revoked. Later drivers can be given one the same way.
- **`ata` is a feed that is read, not one that sends** (#1875). It keeps the low 32 bits of the timestamp counter at each completion, the last 64 of them, and serves `Entropy.Timings`, whose `Take` returns them and forgets them. `random` takes them on its timer, every second until it is seeded and at each reseed after, and credits them as its own source, with the same limits. `ata` never calls anything to feed the pool.
- **A feed's partial batch is checkpointed with it,** so its timings could be read from the disk. The counter starts again at each boot, so after a restore it is behind them: a batch whose timings go backwards is dropped, not sent.
- **The service doesn't trust the claim.** It credits `Bits` up to the smaller of 8 per byte and one per 4 bytes of data, and each source to at most 64 bits a second.
- **Data that an outsider can see is never credited.** What a driver read from the disk, or a frame's contents, is public, and its timing may not be.
- **The checkpoint isn't a source.** The pool and key that come back from a checkpoint are mixed in, and never credited (section 5).

#### Seeding without `RDRAND`

A processor without `RDRAND`, or with `distrust-cpu-random`, is seeded by the feeds alone: 256 events, at one bit each, with at most 64 bits a second from each source. A test boot has no keys or mouse events, so it is seeded by the disk and the network, and the disk carries it: in four seconds, at its 64 bits a second (see the measurement below).

#1875 measures the time from the service's start to its first seed on QEMU's default processor, in test-boot and the install tests, and on a restore. The limit is **10 seconds**, in every one of them. If any of them takes longer, the service adds a fourth source of its own: it times its own work with the timestamp counter, in the manner of the Linux jitter source, and credits it at one bit for each 64 samples. That fallback is built only if the measurement needs it; it needs no change to this decision.

`random` writes `random: seeded after N ms` to the boot console when it is first seeded after it starts and after each restore, and test-boot fails if N is more than 10,000. Measured by #1875 on QEMU's default processor:

| Feeds | At the install | After the restore |
|---|---|---|
| All | 4000 ms | 4020 ms |
| Without the network card | 4000 ms | 4000 ms |
| Without `ata`'s timings | not seeded during the install | 154,420 ms |

The limit is met by `ata` alone, at its 64 bits a second; on a test boot the network and input feeds credit little. Every machine that Rose installs on today has `ata`, its only disk driver, so the fallback isn't built. It is needed before a machine can run without `ata` (#2231, with AHCI, #2044, and NVMe, #2045).

### 5. Restore

The service implements `Processes.Restorable` (ADR 0004). The kernel delivers `Restored` before the service handles any other message, so no `Read` can reach it first. The handler:

1. **Clears the seeded flag** and sets the credit to zero.
2. **Adds one to the generation number,** and replaces the key with HMAC-SHA-256, keyed by the old key, of the generation number and fresh input: the processor's generator, the timestamp counter, the kernel's tick count and the clock's two readings, `Monotonic` and `Realtime` (ADR 0020). The clock's own restore has run before it answers, so they are the restored clock's. None of them is credited: a clock can be set, and the time is public.
3. **Starts the pool again,** and sets the reseed timer again, since a timer isn't in the checkpoint's memory.
4. **Reads the kernel's command line again,** since a restore can be a boot with other words.
5. **Leaves the service unseeded,** unless the processor's generator has just given it enough credit. Until it is seeded again, `Read` raises `Not_Seeded`.

What follows from it:

- **A restored machine never repeats output.** The key and the generation number have changed, and the bytes that it returned after the checkpoint are not returned again.
- **The disk doesn't hold the future output.** Someone who has the disk has the key at the checkpoint, and can compute what the service would have returned if it had continued. It doesn't continue: restore mixes in input that was never on the disk.
- **The disk doesn't hold the past output.** Each `Read` erased the key that made it.
- **The install image and a cloned disk** start the same way as a restore: unseeded, with nothing credited, and different from each other as soon as they take different input.

### 6. The service

- **A new driver, `src/drivers/random`,** laid out like `clock`. The install launches it once, as a persistent process, so that the caps that other persistent processes hold to it stay valid across a restore, which a server that was started fresh at every boot would not.
- **Its `.driver` file asks for** an endpoint and a signal, the timer, the kernel's tick count, the boot loader's tag 1 (the kernel's command line), `ata-timings` (`ata`'s `Entropy.Timings`) and `boot-console` (init's boot console, for the line in section 4). The install gives it a `Time.Clock`, which the restore handler reads. The caps of `ata` and the boot console are to boot servers, which the kernel maps to the new boot's at a restore (ADR 0080), so they hold across every boot.
- **Its line in `install.list` comes straight after `clock`,** and `clock` moves up to straight after `caps`. The feeds `input`, `virtio_net` and `e1000` come after both, and are launched with an `Entropy.Source` as their role `Entropy.Source_Service` (`provides_random` on `random`'s line and `requires_entropy` on theirs). Nothing in `clock` needs the console, and the order matters only at install. `random` writes to the boot console, not the persistent console, which is installed after `input`.
- **It publishes `Entropy.Random`, `Entropy.Sink` and `Entropy.Source`,** and the install hands out each one separately: `Entropy.Random` to the command registry for `Entropy.Random_Service` roles and to the servers that use it (`net`, `dns`), `Entropy.Sink` freely, as the role `Entropy.Sink_Service`, which the install and petal give to any command that declares it, `Entropy.Source` to the feeds and no one else, one made for each.
- **`ata`'s timings are taken, not given** (#1875). `ata` is on the pager's path: a call from it to a persistent process that was paged out would wait for `ata` itself. So `random` holds a cap to `ata`'s `Entropy.Timings`, which holds across a restore (ADR 0080), and takes the timings on its own timer. Completions while `random` isn't running, as at the start of a boot, are kept up to the last 64.
- **An update replaces it** (ADR 0032). Its state is the key, the generation number, the pool's digest, the credit, the seeded flag, the reseed interval and the caps given to `Notify_Seeded`. The new version mixes the timestamp counter and the processor's generator into the key before it serves anything. A handover is within one boot, so the new version keeps the seeded flag.
- **ChaCha20 and HMAC-SHA-256** have no heap and no generics, so the same code builds for either target. Both have published test vectors, and both are good candidates for the SPARK work (#42).

### 7. Clients

- **A command asks for a generator with an `Entropy.Random_Service` role** in its declaration (ADR 0002), and the shell binds the system's `Entropy.Random` unless a user binds another, with petal's prefix `with random-service=COMMAND` (ADR 0002, section 1, as amended by #2228). As with `Time.Clock_Service` (ADR 0020, as amended by #1455), the main that idle generates opens it for `Rose.Random` before the command's main runs. A test binds a fixed one, which is any server that implements `Entropy.Random`: the tests' is `fixed_random`, whose bytes are ChaCha20's keystream under a zero key and nonce, so the boot test knows them (RFC 8439, appendix A.1). `http_reader` has the role (ADR 0071, section 4).
- **`Rose.Random` reads from the cap once it is open:** bytes, words, and a value in a range without modulo bias. A program that hasn't opened one keeps today's behaviour, which is not good enough for secrets, and a new function says which it is. `Ada.Numerics` `Reset` with no argument draws from it.
- **`net` and `dns` are given its cap,** in place of `Rose.Random` (ADR 0007, section 9).
- **There is no generator in the client in the first version.** A client that cached bytes, or ran its own ChaCha, would be a persistent process with the problem in the Context: its cache goes back with its checkpoint. The first version has each request go to the service. A later version can add a client-side generator that implements `Restorable` and drops its state in `Restored`.

### 8. The questions that were open

- **Whether to trust the processor's generator:** yes, by default, with `distrust-cpu-random` to turn it off (section 4).
- **The credit for each timing source:** one bit an event, at most 64 bits a second for each, and measured (section 4).
- **Whether a user-mode cycle counter is available:** it is; `Rose.Random` uses it.
- **Fail or degrade before the first seed:** fail, with `Not_Seeded`. Nothing needs randomness for secrets at boot, and `Rose.Random` serves the values that only have to differ.
- **The reseed schedule:** one second, doubling to 60 (section 3).
- **How a client waits:** `Notify_Seeded`, with a signal cap (section 3).
- **How large a `Read` can be:** 4096 bytes (section 1).
- **Who may hold `Entropy.Sink`:** anyone. A membrane can still remove it from a job.
- **A client-side generator** is left for a later version (section 7).

### 9. The processors the tests run on

- **test-boot and the install tests keep QEMU's default processor,** so that the path without `RDRAND` is always tested, and its time to the first seed is measured on every run.
- **One extra run uses `-cpu qemu32,+rdrand,+rdseed`:** the default processor with only those two instructions added. It tests the path that credits the processor's generator. The restore test of #1877 runs on both.
- **Never `-cpu max` in a test.** It turns on every feature that QEMU emulates, so code that picks a path by `CPUID` (AES-NI for TLS, #1857) would be tested only with the feature present, and the software path that older machines run would go untested. Under KVM (#1637) it would also make the results depend on the CI runner's processor. `-cpu max` stays where #1260 put it: the hand-run scripts.

## Consequences

- **Rose gets a generator that is safe to restore.** That is the part that Linux added late, for virtual machines, and Rose needs from the start.
- **Reading never waits.** A command that needs bytes before the service is seeded gets `Not_Seeded`, and can ask to be signalled.
- **Boot time may depend on entropy.** On a processor with no `RDRAND`, the service is seeded only when the feeds have credited 256 bits. The limit is 10 seconds, measured on every test boot, with a fallback if it is missed.
- **A bug in a driver can't reduce the entropy,** because mixing can't make the pool worse. It can claim too much credit, and the service's limits are for that.
- **Every read is a round trip.** That is the cost of the first version, and the same as every other call to a server.
- **`clock` moves up in the install order,** and restore gains a step at every boot: giving `ata` its feed.
- **The kernel gets no new interface.**

## Alternatives considered

- **A generator in the kernel,** as Linux has. The kernel would hold a pool, a credit policy and a generator for every process to share. Rose's kernel has mechanism, not policy, and a kernel target without generics or a heap makes a pool harder to write than the same code in a server. The kernel would also be one more thing that a checkpoint has to treat specially.
- **A boot module with a fixed object id,** as this ADR first proposed. A boot module starts afresh at every boot, so it would reseed without `Restored`, but restored caps to it depend on the order it registers its endpoints in (ADR 0080), and an update can't replace it. The clock showed that an installed driver is the better fit.
- **BLAKE2s for the pool,** as this ADR first proposed. It is faster than HMAC-SHA-256, but the pool is hashed a few times a second, and BLAKE2s would be code that only this service uses.
- **`-cpu max` for the tests,** so that every test boot seeds at once. It would leave the path that most of Rose's hardware needs untested (section 9).
- **Only the service's own jitter,** with no credited feeds. It needs no caps for the drivers, but on its own it is a guess about the processor's timing, and the feeds are events that an outsider can't see. It stays the fallback.
- **A blocking pool with an entropy estimate for every read,** as `/dev/random` was. It stops processes without making them safer, and estimates of how much entropy a timing has are guesses. Modern Linux dropped it.
- **Fortuna,** with 32 pools and no credit. It is a good design with more parts, and the seeded flag here does most of the job. It could replace the pool later, behind the same interfaces.
- **A seed file instead of a persistent service,** as systemd does. In Rose the checkpoint is the persistence, so a file would be a second copy with the same replay problem, and it would need the file system before the first seed.
- **Credit as an argument of every `Add`.** That makes everything that holds a sink a possible source of overclaimed credit. A separate interface lets the install decide who can claim.
- **One interface with a mode,** for read and write. Reading and adding are different rights, and ADR 0012 already uses the interface, not a mode, to carry a right.
- **Leave `ata` out of the first version.** It saves restore's step at every boot, but a test boot has no key events, and the disk is its busiest feed.
- **`ata` calls an `Entropy.Source`, given again at every boot** (this decision before #1875). A send that can't block still blocks on its buffer, and `random` can be paged out while `ata` waits for it: `ata` would be waiting for itself.

## Follow-up work

- #1871: the ChaCha20 core, with the RFC 8439 vectors, and the pool's use of HMAC-SHA-256.
- #1872: the `Entropy` group, its three interfaces and its role, and the generated clients and servers.
- #1873: the `random` driver: pool, generator, seeding, credit limits, the `Restored` handler and the handover.
- #1874: its `install.list` line, `clock` moved up, the flags, and the caps the install grants.
- #1875: the feeds from `ata` (taken by `random`), `virtio_net`, `e1000` and `input`, the `Entropy.Sink_Service` role, and the measurement of section 4.
- #1876: `Rose.Random` over the role, `net` and `dns`.
- #2231: the jitter source of section 4, before a machine can run without `ata`.
- #1877: a restore test, on both processors: take a checkpoint, read, restore, and check that the bytes differ and that `Read` raises `Not_Seeded` until the service is seeded; and a section in the Rose Book.
- ADR 0007, section 9, and ADR 0020's note on this ADR, when #1876 lands.
