# 72. Time from the network

- **Status:** Accepted
- **Date:** 2026-12-20
- **Related:** #1879 (the tracking issue), #1880 (this ADR), #1881 to #1885 (the pieces), #1826 (the clock after a restore under load), #476 (random numbers for secrets), #193 (a finer clock), #1853 (TLS), [ADR 0004](0004-restore-notification.md) (restore notification), [ADR 0006](0006-signals.md) (signals), [ADR 0007](0007-networking.md) (networking), [ADR 0016](0016-random-numbers.md) (random numbers), [ADR 0020](0020-clock.md) (the clock), [ADR 0021](0021-privilege.md) (privilege), [ADR 0071](0071-tls-1-3.md) (TLS 1.3)
- **Amended by:** #1885, an administrator's list of servers, which can give ports, set with `time_servers` (sections 2, 5 and 6)
- **Amended by:** #2342, rounds that go round the list, and failures that aren't refusals (sections 6 and 7)

## Context

Rose's real time comes from the RTC, read when the clock starts and at each restore, and then from the kernel's tick counter (ADR 0020). Nothing corrects it:

- **It drifts.** After the start it is as good as the timer's crystal, and a day can be off by a second or more on hardware. ADR 0020 says that correcting it "has to slew and not step, and is for later".
- **After a restore it can be held back.** If the RTC reads earlier than the clock's last reading before the checkpoint (`Last_Real`), the clock is held at `Last_Real`, behind the real time by the length of the downtime, and `Realtime_Is_Trusted` is False until someone calls `Set_Realtime` (ADR 0020, section 4). #1826 is a case of it under load: the clock starts seconds behind, untrusted.
- **A dead RTC** starts the clock in 2000, untrusted.
- **Only an administrator can set it,** with `sudo time set_date` (ADR 0021), which holds `Time.Clock_Admin`.

TLS makes the untrusted clock matter: ADR 0071 refuses every certificate chain while `Realtime_Is_Trusted` is False (section 5). After a restore that leaves the clock untrusted, https is broken until someone sets the time.

What Rose has that a network time client builds on:

- **UDP.** `Network.Service.Open_Datagram` gives an endpoint connected to one address and port, which survives a restore with its queue emptied. With `Notify`, a server reads it without waiting, as `dns` does (ADR 0007).
- **A model to follow.** `dns` is a persistent driver, installed with `requires_network provides_resolver`, which reads its name servers from `Network.Status`, implements `Restorable`, and writes to the console only on a test install.
- **Signal timers,** whose expiry isn't lost (#1073).
- **The clock's state.** `clock` keeps `Last_Real`, the latest real time it returned, which a restore carries over in its checkpoint, and decides whether the time is trusted.
- **DHCP.** `net` parses options 1, 3 and 6 now, not option 42, the network's time servers.

## Decision

### 1. A client that steps the clock

Rose gets an SNTP-style client: client mode of NTP version 4 (RFC 5905, RFC 4330), unicast, asking several servers. It corrects the real time in one step when it is off by more than a threshold, or not trusted, and leaves it alone otherwise.

- **Step, not slew.** The clock reads in ticks of 10 ms (ADR 0020), so a slew would move in steps of a tick anyway, and needs an operation to change the clock's rate. Slewing is for when the clock is finer (#193).
- **The threshold is 0.5 s.** Smaller offsets are within what file times and certificates need, and correcting them by stepping would make the time jump often.
- **Not in this decision:** serving time to other machines, broadcast and manycast modes, the full clock filter and discipline of RFC 5905, leap seconds (Rose's real time has none, ADR 0020), and NTS (section 9).

### 2. A persistent `ntp` driver

A new driver, `src/drivers/ntp`, launched once at the install, persistent and replaceable (#1094). Init launches it, as it launches `zones` and `media`, and gives it its caps as roles of the launch call (#1884). It holds:

- **`Network.Status`,** for the time servers that DHCP gave (section 5).
- **A `Network.Remote_Hosts` and the `Resolver`,** to reach the servers and resolve their names. Init holds net's and dns's, and gives them for the roles `Network.Remote_Hosts_Service` and `Network.Resolver_Service`. An install flag such as `requires_resolver` can't give them: the word of install flags has no bit left, and an install message holds four caps, two of them the standard streams.
- **A timer,** for polling (section 6).
- **`Time.Clock_Sync`,** to correct the clock (section 3), for the role `Time.Clock_Sync_Service`. It holds no `Clock_Admin`.
- **The library's `rose-core` directory,** read-only, for the default list (section 5).
- **The library's `rose-core/settings`,** writable, for the administrator's list (section 5, as amended by #1885). Init gives it to `zones` already, for the system's zone (ADR 0079, section 8), so it costs no new library directory.

It writes nothing to the console, except on a test install, as `dns` does.

### 3. A narrower authority: `Time.Clock_Sync`

`ntp` doesn't hold `Clock_Admin`, which can set any time in the RTC's range. The clock serves a narrower interface for it:

```ada
interface Time.Clock_Sync : Time.Clock is

   procedure Correct_Realtime (Offset : Core.Units.Duration);
   --  Add Offset, in nanoseconds, to the real time, and write it to the
   --  RTC, as Set_Realtime does. Makes Realtime_Is_Trusted True. Fails,
   --  changing nothing, if the result breaks a rule of ADR 0072,
   --  section 4.

end Time.Clock_Sync;
```

- **An offset, not a time.** A server's answer is an offset from the clock at the moment the reply arrived. Adding it in the clock means the time spent getting the call to the clock isn't an error.
- **The rules are in the clock,** which holds the authority, so that a broken or replaced `ntp` can't move the clock past them.
- **It is a new interface, and `Clock_Admin` doesn't change.** It extends `Clock`, as `Clock_Admin` does, and one object serves all three. Init gives it only to `ntp`, and keeps no copy. Its role, `Time.Clock_Sync_Service`, has the category `time` (ADR 0021). Petal never holds it, so no command can declare it.

### 4. Which corrections the clock accepts

What an attacker gains from the clock depends on the direction it moves. A clock moved **back** makes certificates that have expired look valid again, and is the one that matters to TLS. A clock moved **forward** makes valid ones look expired, which stops https but lets nothing through.

`Correct_Realtime` refuses:

1. **A time earlier than the restore floor.** The floor is the clock's `Last_Real` when it was last restored, or 0 if it hasn't been. No restore can legitimately be earlier than the latest time the system had seen before its checkpoint. Only `Set_Realtime` (`set_date`) can move the clock below the floor.
2. **A step back of more than 60 seconds while the time is trusted.** Drift takes far longer than that to build up between polls, so a larger step back means the servers or the path are wrong, and an administrator has to decide.

It accepts any step forward, and any step at all while the time isn't trusted, down to the floor.

### 5. Which servers

- **The network's, first.** `net` parses DHCP option 42 and asks for it in the parameter list, and `Network.Status` gets two operations, `Time_Server_Count` and `Time_Server`, after `Name_Server`. Released interfaces only grow, and these are added at the end.
- **A default list, always as well.** A text file of server names in `//library`, installed with the system, as the display's defaults are (ADR 0051): `//library/rose-core/ntp-servers`, in the base package's directory (ADR 0060), a name or an address a line, with `#` comments. `ntp` reads it when it starts and after a restore. Without the file it asks the four names below; with a file that has no names, only the network's servers. Rose should apply for a vendor zone of the NTP Pool (`rose.pool.ntp.org`), as the Pool asks operating systems to; until then, the list is `0.pool.ntp.org` to `3.pool.ntp.org`.
- **Up to four servers a round,** each from a different name or address, resolved again each round through `dns`, which keeps answers for their lifetime.

Amended by #1885. An administrator sets the servers, and a server can give a port:

- **An administrator's list, in place of the default list.** `//library/rose-core/settings/ntp-servers` has the form of the default list. When it is there, `ntp` asks its servers after the network's, and not the default list's. `ntp` writes it, through its `rose-core/settings`, and serves `Time.Time_Servers_Admin`: `Set_Servers` writes the list, or removes it when the list is empty, and `Servers` gives the servers that `ntp` asks now. Init gives the interface to the rights broker, which grants it for the role `Time.Time_Servers_Admin_Service`, in the category `time`, as it grants `Clock_Admin`. The command `time_servers` shows the servers, and with `sudo time`, sets them, or with `--default` goes back to the default list.
- **A server can give a port,** after a colon, as `10.0.2.2:41231`; without one it is NTP's port, 123. A line that isn't a server is left out of a list that `ntp` reads, and `Set_Servers` refuses a list that has one.
- **Two servers differ in their address or their port.** Two ports of one address are two servers only when a list names them so, as a test does to reach two servers on the host through QEMU, whose only address for the host is 10.0.2.2.

### 6. When it asks

- **At start, and at every restore.** `ntp` implements `Restorable` (ADR 0004). On `Restored` it starts a round at once, since the clock may be held at the checkpoint's time and untrusted. That is what lets https work again soon after a restore.
- **Until the clock is set, often:** a round every 2 seconds, backing off to 64 seconds.
- **Then rarely:** a round every 1,024 seconds, and never more than one request to a server in 64 seconds.
- **A Kiss-o'-Death** `RATE` doubles the interval for that server, and `DENY` and `RSTR` drop it, until the next restore.
- **Rounds go round the list** (#2342). A round after one that agreed starts from the first server, the one most preferred. A round after one that didn't starts after the last server that it asked, so that dead servers at the head of the list, such as four from DHCP, don't keep the defaults from being asked.
- **If `net` can't be asked** for its servers, as while it is replaced, `ntp` keeps asking the servers it has, with what it knows of them, such as a `DENY` (#2342).
- **Each round is short.** `ntp` sends to every server of the round, and takes the replies that arrive within 2 seconds, on its datagrams' signals (ADR 0006), so it never waits in `net`.
- **When an administrator sets the servers** (section 5, as amended by #1885), `ntp` starts again as after a restore: it reads the lists again, asks a server again that a Kiss-o'-Death dropped, and starts a round at once.

### 7. A round

For each reply (RFC 5905, section 8):

- **Rejected** if it isn't mode 4 (server), if its origin timestamp isn't the one sent, if it is a Kiss-o'-Death, if its stratum is 0 or 16, if its leap indicator is 3 (not synchronised), if its transmit time is zero, or if its round-trip delay is over 1 second.
- **Otherwise** its offset and delay are computed from the four timestamps, with the clock's `Realtime` for the local ones, in nanoseconds since 1970, across NTP's era boundary in 2036.
- **Its version** isn't checked: replies of version 3 are taken, as most clients take them. Only the mode has to be server.
- **A delay below zero is taken as zero.** With the clock's ticks of 10 ms, the local round trip can measure shorter than the time the server spent between receiving and replying; RFC 5905 takes such a delay as its precision.

Then:

- **Agreement:** at least two replies, from different servers, whose offsets are within 100 ms plus half their delays of each other. The offset used is the median of the largest agreeing set, the mean of the middle two when the set is even. If two different sets tie for the largest, such as two pairs that disagree, the servers disagree about the time, and there is no agreement (#1881).
- **No agreement, no correction.** The clock stays as it is, trusted or not, and the next round is sooner.
- **A correction** is made if the clock isn't trusted, or the offset is more than 0.5 s (section 1), with `Correct_Realtime`. If the clock refuses it (section 4), `ntp` doesn't try that offset again until a later round disagrees with it.
- **A failure isn't a refusal** (#2342). The clock refuses by raising, so its reply carries a reason. A call to the clock that fails without one, as while the clock is replaced, and a round that a failed call to `net`, `dns`, the clock or the timer cuts short, are taken as a round that didn't agree: `ntp` asks again soon.

### 8. Requests that can't be guessed

A request carries a transmit timestamp of 64 random bits, not the time, as the IETF's draft on NTP data minimization recommends, and goes out from a port `net` chooses at random (RFC 9109). A reply is taken only if its origin timestamp is those bits, so an attacker off the path has to guess them.

The bits come from the `Random` cap once ADR 0016's service is built (#476). Until then they come from `Rose.Random`, which is weaker on a processor without RDRAND, but a request's bits matter only until its reply arrives.

### 9. What "trusted" means now

`Realtime_Is_Trusted` was True when the RTC was believed, or an administrator had set the time. It is now also True after a correction from servers that agreed (section 7).

That is trust in agreeing servers that aren't authenticated: an attacker on the path to all of them can still move the clock forward, or back as far as section 4 allows. NTS (RFC 8915) authenticates servers with TLS 1.3, and is for after #1853. Its key exchange needs a trusted clock to check certificates; certificates are valid for months, so a clock that is roughly right is enough to start it.

## Consequences

- After a restore, the clock is set again within seconds when the network is up, and https works again (ADR 0071).
- The real time stays within half a second of the servers', where they agree, instead of drifting.
- #1826's clock that starts seconds behind after a restore is corrected by the first round.
- A machine with no network, or one that can't reach two time servers that agree, keeps the clock it has, trusted or not, as now.
- Rose sends a few small packets to public servers every 17 minutes, and at every restore.
- The clock can still be moved forward by an attacker on the path, which stops https without letting anything through. Moving it back is limited to 60 seconds while it is trusted, and never below the restore floor.

## Alternatives considered

- **Porting chrony or ntpd.** Full NTP, with slewing and filtering. Large, written for Unix, and more than Rose's 10 ms clock can use.
- **Giving `ntp` the full `Clock_Admin`.** Simpler, but anything that took over `ntp` could set any time, and the rules would be `ntp`'s to keep.
- **Trusting a single server,** such as the one DHCP gives. One wrong or forged answer would set and trust the clock. Agreement among servers is the least protection that doesn't need authentication.
- **Setting the time without making it trusted.** TLS would stay broken after a restore until an administrator acted, which is the problem this solves.
- **Time from the HTTP `Date` header of servers Rose talks to,** as some devices do. One second of resolution, and only while something is fetching.
- **Building NTP into `net` or `clock`.** `net` has no business with the time, and `clock` is not on the network, is single threaded, and would wait in `net`.

## Open questions

- **A network with one reachable time server,** such as one whose firewall blocks the Pool: Rose never agrees, and the clock is never set from the network. A setting that lets the administrator trust one named server is a possible answer.
- **The NTP Pool vendor zone:** applying for `rose.pool.ntp.org`, and its terms.
- **How a user changes the server list:** answered by #1885, with `time_servers` (section 5).
- **Whether a correction should be logged** where an administrator sees it, as setting the time might be (ADR 0020, open questions).

## Implementation

The tracking issue is #1879:

1. The packet, offset and agreement code, as a library tested on the host (#1881).
2. DHCP option 42 in `net`, and `Network.Status.Time_Server_Count` and `Time_Server` (#1882).
3. `Time.Clock_Sync` in `clock`, with the rules of section 4, and the `ntp` driver (#1883). The clock's command returns `Clock_Sync` as its third result, after `Clock_Admin` and `Replaceable`, and keeps the restore floor in its handover state. `ntp` was to take net's `Remote_Hosts` and `Status`, dns's `Resolver` and `Clock_Sync` as install caps; step 4 gives them as roles instead. Its schedule, from section 6, is `NTP.Polling`, tested on the host with the packet and selection code. Until step 4 the install saves `ntp` without launching it, and `ntp` asks `0.pool.ntp.org` to `3.pool.ntp.org` after the network's servers.
4. Installing `ntp`, its caps and the default list (#1884). The install gives init the clock's `Clock_Sync`, as the third cap of the message that gives it the clock. After the install, init launches `ntp` with the roles of section 2 and the library's `rose-core` directory, and deletes its `Clock_Sync`. `ntp`'s install caps are only those of `ntp.driver`. The install copies the list to `rose-core/ntp-servers`, in a directory that it makes already: init has room for 32 library directories, and a test install uses them all (#1504).
5. A boot test against a responder on the host, and a section in the Rose Book (#1885). QEMU's user-mode network passes a datagram for 10.0.2.2 to the host's loopback, and `scripts/ntp-fixture.py` answers on two ports there that the kernel chooses, so that tests side by side don't share them. A guest can't reach port 123 that way, and needs two servers to agree, which is why the administrator's list and its ports are in this step (section 5, as amended). `make test-ntp-boot` checks that the clock doesn't move for answers at stratum 16 or a Kiss-o'-Death, is corrected to the servers' time, doesn't step back while it is trusted, is trusted again at once after a restore, and doesn't go below the restore floor.
