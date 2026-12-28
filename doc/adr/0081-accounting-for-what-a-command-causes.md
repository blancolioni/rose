# 81. Accounting for what a command causes

- **Status:** Accepted
- **Date:** 2026-12-26
- **Amended by:** #2413, where an account's trace is kept in kernel heap pages, not pages that its maker gives (section 7)
- **Related:** #1837 (`time`), #1836 (the call profiler), #2139 (their tracker), #1442 (run-time trace flags), #193 (fine time), #194 (per-process accounting), #1834 (the page cache, whose measurements started this), [ADR 0054](0054-observing-the-system.md) (observing the system), [ADR 0055](0055-pipes.md) (pipelines), [ADR 0015](0015-process-ownership.md) (process ownership)

## Context

A command's time is mostly not its own. In December 2026 a warm `list` took about 230 ms, and the sampled split was about 140 ms in ata, mem, store and partition serving its page faults, 43 ms in `render`, 17 ms in `list` itself and 10 ms in exec and elf loading the two programs. None of that was charged to `list`. Rose's system calls are calls to other processes, and a page fault is a message to mem, which calls the store, which calls the partition and ata, so the time a command causes is spread along chains of calls through processes that it doesn't own.

What exists:

- **Per-process counters** (ADR 0054): ticks of CPU time, calls made and messages received in the kernel, and faults in mem. They are each process's own, so a server's are the total for everyone it served, and an observer reads them only while the process is alive.
- **A fine clock** (#1837): `Time.Clock.Monotonic` adds the time since the latest tick, from the time-stamp counter, so `time COMMAND` says how long a command took, to the microsecond. It can't say where the time went.
- **`trace-launch`**, a boot flag that logs every call and reply to the serial port, for the whole system, at 10 ms resolution, slowing what it measures.

`time` (#1837) is to say, for each stage of a pipeline, its own CPU time, its calls and faults, and the time that servers spent on its behalf, named by what they served. The call profiler (#1836) is to show the same as a tree, call by call. Both need one rule for when a server's time is a command's, and a place for the numbers that outlives the command's process, since petal reads them after the stage ends.

## Decision

### 1. An account collects what a command causes

- **An account is a kernel object** that counts, for the processes charged to it: CPU time in cycles of the time-stamp counter, calls made, page faults by access (read, write, execute), and the time that other processes spent serving them (section 3).
- **A process is charged to at most one account,** which it takes from its creator (section 2). Most processes have none, and then nothing is counted beyond ADR 0054's counters.
- **An account outlives the processes charged to it.** Petal reads it after a stage has ended, and releases it when it is done. It holds no process alive and keeps no process's memory.
- **An account is not saved in a checkpoint.** Its counts are for a run that a restore interrupts; after a restore, reading one fails, and petal says that the time was cut short by a restore.

### 2. Who is charged to an account

- **A process created while its creator is charged to an account is charged to it too.** Petal makes an account for each stage and launches the stage's command while charged to it; exec and elf create the process while serving petal's call (section 3), so the new process is charged to the stage's account, and so is everything it launches in turn.
- **Petal charges itself for the length of a launch call.** The kernel gives a process a way to be charged to an account it holds, and to stop being charged, for a span of its own work. Petal's own time while it waits is then counted too: launching is part of the stage.
- **A persistent server is never charged to an account by creation:** it exists before the command, and is counted only while it serves (section 3).

### 3. A server's time is charged to the account it serves

- **A call carries the caller's account.** When a process receives a call, it serves the caller's account until it replies to that call, or receives another. Its CPU time meanwhile is counted twice: as its own, as now, and as served time in the caller's account.
- **A call made while serving carries the account served.** mem, serving a fault charged to `list`'s account, calls the store, which then serves `list`'s account too, and so on to ata. A chain of calls is charged to the account at its start, however deep it goes.
- **A page fault is a call to mem from the faulting process,** for this rule: the kernel sends it with the faulting process's account.
- **A send without a reply,** such as a signal, carries no account: the receiver's work after it is its own.
- **Served time is kept by what was served.** An account keeps its served time in up to 16 entries, each the interface of the call that started the serving at that server, as `Rose.Endpoint_Names` names it (`Processes.Memory.Page_Fault`, `Storage.Region_Access.Get`, ...), and one entry for the rest. It doesn't name the server's process, so an account shows what was done for the command, and not how the system's servers are arranged, as ADR 0054 shows only interfaces at the edge of an observer's scope.
- **The rule is approximate where serving isn't a call and its reply.** A server that holds a call and replies later from another thread (#1072), or works between calls, isn't charged to the account for that work. A cache that one command fills and another uses is charged to the first. The ADR accepts both: the aim is to find where a command's time goes, not to bill for it.

### 4. Time is the time-stamp counter's

- **The kernel reads the time-stamp counter at each switch between processes,** and charges the cycles since the last switch to the process that ran, and to the account it was charged to and the account it was serving.
- **An account converts cycles to time with the clock's calibration** (#1837): the clock reads an account's cycles and the counter's rate together, so the kernel never divides.
- **ADR 0054's `CPU_Time` stays in ticks** until it is changed separately (#194); this decision doesn't change what an observer shows.

### 5. Reading an account

- **An account is read through its cap,** in one call that fills a buffer: its counts, and its served-time entries, each an endpoint id and cycles.
- **Petal makes accounts through a kernel cap that the supervisor passes it,** as it passes the statistics (ADR 0054, section 2). An account shows a command's holder only what that command caused, and interfaces of servers that it called, so making one is public: the role is `Processes.Accounting_Service`, which init gives the supervisor.
- **The kernel has 64 accounts at once.** Making one when none is free fails, and `time` then says so and runs the command untimed.

### 6. `time` (#1837)

- `time COMMAND...` runs the command or pipeline with an account for each stage, and when the last stage has ended writes, for each stage: its real time, its CPU time, its calls and its faults by access, and the time spent serving it, by interface, largest first.
- The real time of the line is the clock's, as now; a stage's real time is from its launch to its end.
- `time` writes this as a record of a new type, `Core.Timings.Stage_Timing`, one for each stage, so that `time` output can be sorted and filtered like `ps`'s; petal shows them as a table on the console.
- A background job can be timed once petal records its stages' ends with the clock's time; until then `time` refuses `&`.

### 7. The call profiler (#1836)

- **An account can have a trace,** into which the kernel writes a record of each process made into the account, each serving of one of its calls or page faults and the end of each, and each run of a process charged to it or serving it, at the switch away from it: the counter's value, what happened, the endpoint id or the cycles, and which of the account's processes it was. A process is named by its number in the trace, in the order that the trace met it, not by its pid, so a server serving the account appears only by the interface it serves, as in section 3.
- **The trace is kept in kernel heap pages** (amended by #2413), up to as many as the account's maker asks for, at most 64. The kernel takes them as the trace fills, only while its heap has room to spare, and frees them when the account is released. One account at a time has a trace. This first said that the trace was in pages that the maker gives, but a process's page is mem's to page out, and the kernel writes a record at each switch, in whichever process's address space is loaded.
- **The trace is read through the account's Read cap,** from a given record, as many records at a time as the caller's buffer holds.
- **Nothing is printed while tracing.** When the trace is full, the kernel stops writing to it and counts what it dropped.
- **`profile COMMAND...`** runs the command with an account that has a buffer, reads the buffer when it ends, and shows the tree: each call, its inclusive and exclusive time, and the calls made to serve it, with repeated calls under one parent folded together (`page faults ×215`).
- **This needs no run-time trace flags** (#1442): tracing is switched on for an account, not for a process or server, so the servers serving it are traced only while they serve it. #1442 stays for what a server logs, which this doesn't touch.

## Consequences

- `time` can say where a command's time went, and `profile` can show it call by call, for one command while the rest of the system runs, with nothing printed while it runs.
- Every switch reads the time-stamp counter, and every call to a process carries the caller's account: a few words in the kernel's process entry and a few instructions on each call and switch, whether or not anything is charged.
- A server's served time is an approximation (section 3): a held call, a cache, or a thread that works between calls is charged to nobody, or to the command that came first.
- Interfaces, not servers, name served time, so a user's `time` shows no more of the system's arrangement than `ps` does.
- Accounts don't survive a restore. A command timed across one is reported as cut short.

## Alternatives considered

- **Petal reads each stage's process with an observer** when the stage ends. The process is gone by then, or about to be, and a process's own counters don't include what servers did for it, which is most of the time.
- **Charge a server's time to the caller's process, not an account.** The counts would then die with the process, before petal reads them, and a command that launches others would be split over processes that petal never sees.
- **Account by bank** (ADR 0015). A stage's processes do share a bank, but the kernel doesn't know banks, and a server serving the stage runs against its own bank, not the stage's.
- **Sampling,** interrupting at random and noting what runs. It needs no kernel bookkeeping on calls, but says which process ran, not on whose behalf, which is the question.
- **Name servers by process in served time.** Clearer for a developer, but it shows every user the system's arrangement, which ADR 0054 keeps for `sudo observe`. A profile under `sudo observe` could show them; that can be added.
- **Build the profiler on run-time trace flags** (#1442), as #1836 first proposed. A flag for a server traces all its work, for every caller, while the account follows only the command's chain.

## Implementation

1. Kernel: the time-stamp counter read at each switch, and cycles charged to the running process (#194's counters, alongside the ticks).
2. Kernel: accounts, a fixed table of 64; the creation rule (section 2); a call carrying its account, and serving until the reply (section 3); faults carrying the faulting process's account; the served-time table by endpoint id.
3. Kernel: the account cap, `Processes.Accounting_Service`'s kernel cap, reading an account, and charging the caller for a span.
4. Init and the supervisor: the role.
5. Petal: `time` with an account per stage, and the `Core.Timings.Stage_Timing` record.
6. Kernel and a command: trace buffers (#2413) and `profile` (#2414), under #1836.
7. Tests: a self test that a chain of calls is charged to the caller's account, a test-boot check of `time`'s served time for a command that faults, and the Rose Book's section on observing.
