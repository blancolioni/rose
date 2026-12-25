# 54. Observing processes, memory and load

- **Status:** Accepted
- **Date:** 2026-12-02
- **Amended by:** #198, step D1 (2026-12-07): a bank names its scope with a token, not a `Bank_Observer` cap, and the roles carry `Processes.Observer` (sections 1, 2 and 6); #198, step D2 (2026-12-08): petal gets `Observing` through a role, and a new observer for each command (section 2); #198, step D3 (2026-12-08): a command takes the system observer as an optional role (section 2); #1446 (2026-12-08): the user observer comes from the token that the session's `User` gives (section 2); #1266 (2026-12-13): the caps are read through a kernel cap of their own, slot by slot, and listed by a command of their own, `inspect` (sections 3 and 6); #1930 (2026-12-21): the log server counts the pages it reads and writes, which `observe` adds to the store's (sections 5 and 6); #1876 (2026-12-25): the token comes from `Rose.Random`'s fallback, since the store can't call the random driver
- **Related:** #1341 (this decision), #198 (`ps` and `stats`), #1266 (inspecting another process's caps), #1038 (`caps`), [ADR 0014](0014-banks.md) (banks), [ADR 0015](0015-process-ownership.md) (process ownership), [ADR 0021](0021-privilege.md) (privilege), [ADR 0023](0023-kernel-capability-table.md) (the kernel capability table), [ADR 0035](0035-system-directory-and-special-files.md) (the system directory), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0048](0048-records-and-views.md) (records), [ADR 0049](0049-text-renderings.md) (text renderings)

## Context

Nothing inside Rose can see what the system is doing. The kernel draws a status line on the console every 20 ticks, with the current process, the tick count, page faults, store reads, dirty pages, physical memory and the kernel heap. Everything else goes to the serial log. A user can't ask which processes are running, how much memory one uses, how busy the machine is, or what a process's caps really are.

Some of the numbers exist:

- **The kernel** has a table of processes, with each one's name, state and priority, and a count of page faults. It counts ticks, but doesn't charge them to processes, and doesn't count invocations.
- **mem** counts each process's faults by kind, and knows its segments and the pages mapped for it.
- **The store** knows each bank's pages and regions (`Storage.Bank.Get_Usage`), and which process owns which bank (`Storage.Process_Banks`).

What's missing is a way to read these from a program, and a rule for who may read what.

On Unix, `ps` shows every process on the machine to every user, with a few fields hidden by uid, and `/proc` puts the same in the file system. Neither fits Rose. There is no global namespace to put `/proc` in, and no uid to filter by. What a process may do is what its caps allow, and observing is something it does, so it needs a cap like anything else.

Two things limit what observing may show:

- **A holder never learns what its own caps are** (#1038). It may be given a cap without learning which process serves it, or which object or operation it names, so that proxies and membranes stay opaque.
- **A process's authority over others comes from banks** (ADR 0015). A process runs against a bank, and whoever holds that bank can end it, or anything below it. The system, each user and each session have a bank (#450).

## Decision

### 1. What you may observe is what your bank holds

- **An observer is scoped to a bank.** It sees the processes whose banks are that bank or below it, and nothing else. A session's observer sees the session's jobs, a user's sees all of that user's sessions, and the system's sees everything.
- **The authority to observe comes from holding the bank.** `Storage.Bank.Observer_Token` gives a random word that names the bank to the `observe` server, and `Processes.Observing.Observe` gives a `Processes.Observer` of that bank's scope for it. The token grants only observing: no storage, no sub-banks and no destroying. Whoever holds a bank can already end everything under it, so seeing it grants nothing new.
- **A token, not a cap** (amended, #198). This decision first had a read-only view of the bank, `Storage.Bank_Observer`, which `observe` would hand back to the store to learn which bank it is. But a server can't recognise a cap it made when the cap comes back to it: a cap is opaque even to the process that serves it. A token needs no new kernel call. The store keeps it in memory only, so a restore or the bank's end makes it name nothing. It is only as unguessable as `Rose.Random`'s fallback, `RDRAND` or the mixed timestamp counter: the store is on the pager path, and can't call the random driver, which is good enough for secrets (ADR 0016; #476, #1876). The token grants observing only.
- **At the edge of the scope, only interfaces show.** A cap held by a process in scope may be served by a process outside it. The observer then shows the cap's interface and operation, but not which process serves it or the server's identifier. So a user sees what their programs hold, but not how the system's servers are arranged.

### 2. Roles

```
role Processes.Session_Observer_Service : Processes.Observer;
role Processes.User_Observer_Service : Processes.Observer;
role Processes.System_Observer_Service : Processes.Observer
  with Category => "observe";
role Processes.System_Statistics_Service : Processes.System_Statistics;
role Processes.Observing_Service : Processes.Observing;
```

- **Petal gives the session and user observers** (amended, #1446). For each, it asks `observe` for an observer of a bank's token. For the session, petal asks its own bank (#517) for the token. Petal doesn't hold the user's bank: the `user` server does, and makes each session's bank from it. So for the user, petal asks the session's `User`, whose `Observer_Token` is the token of the user's bank. Holding the `User` is being the user (ADR 0003), so it shows nothing that its holder couldn't already end. They're public: a user can always see their own processes.
- **A terminal window's session is below the console session's bank,** so the console session's observer sees the windows' processes too, and a window's session sees only its own. The user observer is what lets a window see the rest of the user's sessions (amended, #1446).
- **The system observer is categorised,** and comes from the rights broker (ADR 0021): `sudo observe ps`. Seeing every user's processes, and how the system's servers are arranged, is an administrator's authority. Init gives the broker an observer of the root bank, which the broker hands out through a forwarding object it can revoke, as it does for the clock.
- **A command takes the system observer as optional** (amended, #198; ADR 0021, section 1). It also takes the session observer, and uses the system observer if it was given one. So a plain `ps` lists its own session, and `sudo observe ps` lists every process, with one command and no flag. `ps -u` uses the user observer, which petal always gives, and lists every session of the user's (amended, #1446). Releasing a grant of the system observer ends the grant, as the command's end does, and not the broker's observer.
- **The roles carry the observer itself** (amended, #198), not the bank's authority: a command needs one cap, and the broker can revoke it.
- **Petal reaches `observe` through `Processes.Observing_Service`** (amended, #198), which init gives the supervisor, and the supervisor passes down to each session, as it does the statistics. It is public, since `Observe` gives nothing without a bank's token.
- **Each command gets its own observer** (amended, #198). Petal asks `observe` for one when it launches a command with the role, and releases it when the command ends. An observer is a `Common.Resource`, so a command given a shared one could release it for every command after it, and a command that has ended keeps nothing. Petal keeps its bank's token, and asks the bank again if `observe` refuses it, as it does after a restore.
- **`Processes.System_Statistics` is public** (section 5). It gives totals only, no process names or counts per process.

### 3. What an observer shows of a process

`Processes.Observer` (served by the `observe` server, section 6) gives what `ps` writes as a list (ADR 0048) of `Core.Processes.Process_Info` records. An operation can carry only eight words, so the observer walks the processes with `Next_Process`, and gives each one's fields in a few small calls, as `Files.Directory` gives an entry's (amended, #198). Each call is a fresh reading.

| Field | Type | From |
|---|---|---|
| `Process` | the process's object id | kernel |
| `Name` | `String` | kernel |
| `State` | ready, running, waiting to receive, waiting for a reply, waiting for a page, ended | kernel |
| `Priority` | `Natural` | kernel |
| `CPU_Time` | `Core.Units.Duration` | kernel, ticks charged while it runs (section 4) |
| `Invocations` | `Word_64`, calls and sends made | kernel |
| `Received` | `Word_64`, messages delivered to it | kernel |
| `Faults` | `Word_64`, page faults | mem |
| `Resident` | `Core.Units.Bytes`, pages mapped for it now | mem |
| `Reserved` | `Core.Units.Bytes`, pages reserved from its bank and the banks below it | store |
| `Bank` | the bank's index | store |
| `Parent_Bank` | the index of the bank it was launched against | store |
| `Started` | `Core.Units.Time` | kernel: the tick count when it was created, which `observe` turns into a time with the clock |
| `Persistent` | `Boolean`, false for a transient process (#524) | mem |

- **A list, not a table of text.** `ps` writes the records to its standard output, and petal shows them through its text adapter (#1217), as `list` does for files. `ps | sort CPU_Time` and `ps | filter …` work with no code in `ps` for them.
- **The record only gains fields,** at its end, each with a default (ADR 0048, section 4).
- **Counters cover the process's whole life,** across restores, because a process outlives a boot. They are saved with the process in a checkpoint.
- **A process's caps** (amended, #1266). The observer walks them with `Next_Cap`, as it walks processes, and gives each slot in use with `Get_Cap` (its kind, its access flags, whether it is still valid, its endpoint index and, for an endpoint or receive cap, its endpoint id, which names its interface and operation) and `Get_Cap_Server` (its server's object id and identifier, if the server is in scope, section 1). The process being looked at learns nothing from it.
- **`inspect PROCESS` lists them** (amended, #1266) as `Core.Processes.Cap_Info` records, with the same three observers as `ps`. It is a command of its own because a command's output has one record type, and `ps` writes `Process_Info`. `caps` (#1038) stays apart: it shows a process its own declaration and needs no observer. `Rose.Endpoint_Names`, generated from `endpoint-ids.txt`, turns endpoint ids into names for display.

### 4. Load is counters, and observers compute rates

- **The kernel counts; it doesn't average.** It charges each tick to the running process, or to idle if there is none. It also counts each process's invocations and messages received. These are plain counters that only go up.
- **A rate is two readings apart.** "How busy" is the change in busy ticks divided by the change in all ticks, over whatever window the reader chooses. A `top`-like command reads twice, a second apart. Nothing in the kernel holds a window or a decay constant.
- **The ready queue's length** is a reading, not a counter. It is in `Processes.System_Statistics` (section 5) for anyone who wants to see contention as it happens.
- **A tick is 10 ms,** so CPU time is accurate to a tick, and a process that runs for less than a tick between two others may not be charged at all. Better accounting, with the time-stamp counter at each switch, can come later without changing the interface.

### 5. Statistics for the whole system

`Processes.System_Statistics` gives the totals, which `stats` writes as one `Core.Statistics.Totals` record:

- **Time:** ticks since boot, busy ticks and idle ticks, and `Time.Clock`'s monotonic reading.
- **Processes:** how many there are, how many are ready, and the limit.
- **Memory:** physical pages in all, free, mapped and dirty, and the kernel heap's used and free bytes.
- **Storage:** the root bank's pages and regions, and the pages read from and written to the disks, by the store and by the log server (amended, #1930). The log server writes each checkpoint, and pages mem's memory out and in, without the store.
- **Checkpoints:** when the last one ended, how long it took, and how many pages it wrote.

These are totals, as the status line shows them now. They say how busy the machine is, which anyone at it can tell from how it responds, and nothing about which process is doing what. So the role is public.

### 6. Where it is served

- **The sources keep their own numbers.** The kernel keeps per-process counters in its process table, mem keeps faults and mapped pages, the store keeps banks and their usage, and the log server keeps the pages it reads and writes (amended, #1930).
- **A persistent server, `observe`, puts them together** and applies the scope. Init launches it, with new kernel caps to read the process table and each process's cap slots (two caps, amended by #1266: `Process_Readings` and `Process_Caps`), and caps for mem's, the store's and the log server's new read-only interfaces (the log server's amended, #1930: `Checkpoints.Log_Observer`). Nothing else holds those caps, so the scope can't be bypassed.
- **It decides scope with the store's table** of which process owns which bank, which already survives a restore.
- **It keeps no copies.** Each reading goes to the sources, so a list is as fresh as the call that makes it. A list is read process by process, and a record field by field, so neither is one instant.
- **It serves a `Processes.Observer` for each bank token it is shown,** through `Processes.Observing`, and `Processes.System_Statistics`, to anyone. The store checks the token, and tells `observe` which bank it names and which processes are in its scope (`Storage.Store_Observer`). An observer is a `Common.Resource`: releasing it ends every cap to it, and `observe` serves at most 32 at once.

### 7. Not in this decision

- **Changing anything.** Ending, pausing or changing the priority of a process needs `Process_Control`, or the bank, not an observer.
- **Trace flags and log levels** at run time (#198). Changing what a server logs is a change to the server, with authority of its own, and needs its own decision.
- **Network counters,** which `Network.Status` will gain separately.

## Consequences

- **`ps`, `stats`, a `top`-like command and the cap inspection of #1266 can be written,** each as a short command over records.
- **A user sees their own processes and nothing else** without asking anyone, and an administrator sees everything with `sudo observe`.
- **Narrowing can be shown.** A command given `home` as `in Directory` holds `Directory` caps and not `Writable_Directory` ones, and `ps` and its cap listing show that while it runs.
- **The kernel does a little more on each tick and each invocation:** one counter each. Its process entry grows by a few words, which the checkpoint saves.
- **The status line can stay,** for the console during boot, or go once `stats` and a status bar on the display (project 54) replace it.
- **Proxies and membranes stay opaque** to the processes inside them, and the system's arrangement stays hidden from a user, while a user can still see their own programs in full.

## Alternatives considered

- **`/proc`, or special files under `//system`** (ADR 0035). A directory entry is the same for everyone who can reach it, but what an observer may see depends on the bank it holds. It would also turn records back into text that every reader parses again.
- **One public `ps` that shows everything.** That gives every user a map of every server and every other user's programs, which Rose otherwise keeps behind caps.
- **A categorised role for everything,** so that even your own processes need `sudo`. Seeing your own programs is part of using them, and the bank already gives you more than seeing.
- **Load averages in the kernel,** Unix's decaying one, five and fifteen minute figures. These are three arbitrary windows computed whether anyone reads them or not. Counters let a reader choose its window, and cost the kernel nothing between readings.
- **A process describes its own caps.** #1038 rejected this: a holder that could see through its caps would see through proxies and membranes.
- **Each source serves observers directly,** without `observe`. Each would then apply the scope itself, three times with three chances to get it wrong, and a process list would need three calls for each process.

## Implementation

1. IDL: `Bank.Observer_Token`; `Processes.Observing` and `Processes.Observer`; `Processes.System_Statistics`; `Core.Processes.Process_Info`, `Core.Processes.Cap_Info` and `Core.Statistics.Totals`; the four roles, with the system observer's category.
2. Kernel: ticks charged to processes and to idle, invocation and receive counters, the start time, saving them in a checkpoint, and a kernel cap that reads a process's entry and its cap slots (ADR 0023).
3. mem and the store: read-only interfaces for faults, mapped pages, physical memory, banks and I/O counters.
4. The `observe` server, launched by init, and the rights broker's table entry for `observe`.
5. Petal: binding the session and user observer roles.
6. `Rose.Endpoint_Names` from `endpoint-ids.txt` (#1266).
7. Commands: `ps`, `stats`, and `inspect` for a process's caps (#1266).
8. Tests: a self test that scope holds (a session observer doesn't see another session's processes, and doesn't see servers outside it), and a `test-boot` check that `ps` lists itself.
9. The Rose Book: a section on observing the system.
