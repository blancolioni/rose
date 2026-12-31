# 83. Run-time trace flags

- **Status:** Accepted
- **Date:** 2026-12-29
- **Related:** #1442 (this decision), #198 (where it was split from), #197 (trace events), [ADR 0054](0054-observing-the-system.md) (observing the system), [ADR 0021](0021-privilege.md) (privilege), [ADR 0081](0081-accounting-for-what-a-command-causes.md) (accounting, whose trace this isn't), [ADR 0015](0015-process-ownership.md) (process ownership)

## Context

The kernel can log what processes do, but only if it is told on its command line at boot:

- `log-invocation` and `log-reply` log every call, send and reply, of every process.
- `log-port-io` logs every architecture call, which is how drivers do port I/O.
- `log-page-faults` logs page faults, but only those of processes with the kernel's per-process `Trace` flag.
- `trace-launch` logs the kernel's own events for commands, and lets through the events that processes send with `Rose.Trace` (#197).
- `trace-object-id=N` sets the `Trace` flag on the process with object id N. This is the only way to set it: nothing calls `Start_Trace`.

To change any of them, you have to reboot. Each one, except the page faults, applies to the whole system. Logging every call of every process makes the log too large to read, and slows the system enough to change what is being looked at.

There is one way to change a flag at run time, and it shouldn't exist. `Enable_Kernel_Debug`, endpoint 28 of every process's meta cap, switches invocation and reply logging on or off for the whole system. Any process can call it, and nothing in Rose does.

ADR 0054 left run-time trace flags out (section 7), because changing what is traced is authority of its own. ADR 0081 gave the call profiler accounts with traces, so `profile` doesn't need these flags (section 7). What's left is the developer's question: what is this one process, or this one server, doing right now?

What exists to build on:

- **ADR 0054's observers.** `observe` serves a `Processes.Observer` for a bank's scope. The session's and the user's observers are public. The system's is in the category `observe`, and comes from the rights broker under `sudo`. `observe` alone holds the kernel caps that read the process table.
- **The per-process `Trace` flag** in the kernel's process entry, which the page-fault, reply and message logging already check.
- **The kernel's log lines,** written to the serial log and the console as they are today.

## Decision

### 1. Flags are per process, set while the system runs

Each process entry gets a word of trace flags:

| Bit | Name | Logs |
|---|---|---|
| 1 | `calls` | each call and send that the process makes, and each message delivered to it |
| 2 | `replies` | each reply that the process sends or receives |
| 4 | `page-faults` | each page fault of the process, and its resolution |
| 8 | `port-io` | each architecture call that the process makes |
| 16 | `events` | the kernel's launch events for the process, and the events it sends with `Rose.Trace` |
| 32 | `children` | nothing itself: a process that this process creates starts with the same flags |

The kernel logs an event if the flag is set for the process concerned. For a call, that is either end: a call from a traced process, or to one, is logged. A command-line flag still means every process, as if each had that bit: `log-invocation` is `calls` everywhere, and so on. `trace-object-id` stays, for tracing a process from boot, before `observe` runs, and it sets every bit but `children`.

`children` is how a short-lived command is traced. It is usually gone before a `trace` command could name it. Instead, set `calls children` on the petal that will run it, and every command that petal launches starts traced.

The flags aren't saved in a checkpoint. At a restore every process starts with no flags but those from the command line, as accounts aren't saved either (ADR 0081, section 1). A trace is for looking at a running system, not part of its state.

### 2. The authority to set them comes from an observer's scope, with a category of its own

A new interface, `Processes.Tracer`, is a `Common.Resource` with two operations:

- `Set_Trace (Process : Object_Id; Flags : Word)` sets a process's flags;
- `Get_Trace (Process : Object_Id) return Word` reads them.

Both fail as an observer's do if the process isn't in the scope, or has ended.

`observe` serves a tracer for a bank's scope, as it serves observers: `Processes.Observing.Trace (Token)` gives one, from the same bank token (ADR 0054, section 1). It alone holds a new kernel cap, `Process_Trace` (kernel endpoint 35), which sets and reads a process's flags by object id. So, as with observing, the scope can't be bypassed.

There are three roles, matching the observers':

- **`Processes.Session_Tracer_Service`** and **`Processes.User_Tracer_Service`** are public. You can always trace your own processes: you can already end them, so seeing their calls gives you nothing new.
- **`Processes.System_Tracer_Service`** is in the category `debug`, and comes from the rights broker, which can revoke it, as with the system observer.

The system tracer has a category of its own, not `observe`. Tracing a system server logs the calls that every user makes to it. The data words of those calls are in the log lines, so this is more than seeing how the servers are arranged.

### 3. Output goes to the kernel's log, as it does now

A traced event is the same line that the command-line flag writes today, in the serial log and on the console. Nothing new reads it back.

This means that a user who traces their own command sees the lines only if they can read the log. On today's systems, that is whoever is at the serial port or the console. This is a tool for developers, and it is enough for them. A buffer that a command reads back, as `profile` reads an account's trace, is left for later (see "Not covered").

### 4. `trace` is a command

`trace PROCESS [FLAG]...` sets the flags of PROCESS to the FLAGs, named as in section 1. `trace PROCESS off` clears them, and `trace PROCESS` alone shows them. PROCESS is an object id, as `ps` gives it, or a name, which applies to every process of that name in scope, as with `inspect`.

`trace` takes the tracers as `inspect` takes the observers:

- the session's tracer, by default;
- the user's, with `-u`;
- the system's, under `sudo debug`.

A name is found by the observer of the same scope, as `inspect` finds it. The system observer is in the category `observe`, so finding a system process by name needs both categories: `sudo observe,debug trace mem calls` traces the calls to and from mem. Naming a system process is observing it, so `debug` alone doesn't give it; with `sudo debug` alone, `trace` takes an object id. `trace petal calls children` traces every command that the session's petal launches from then on.

### 5. `Enable_Kernel_Debug` is retired

Meta endpoint 28 fails with `Invalid_Endpoint`, as an unknown endpoint does. It was a switch for the whole system that any process could flip. Section 1's flags replace it, with authority.

### Not covered

- **What a server logs itself.** A server's own logging is still chosen when it is compiled, as mem's `Log_Calls` and `Log_Segments` are. Changing it at run time needs an interface that each server serves, and is a follow-up issue.
- **A trace that a command reads back.** Section 3's lines go only to the log. Reading them in petal would need records kept in the kernel, as ADR 0081, section 7, keeps an account's. That can build on this ADR's flags later.
- **Filtering by endpoint or interface.** A flag traces all of a process's calls. Narrowing that to one interface is a refinement for later.

## Consequences

- **A server can be traced without a reboot,** and only that server: `sudo debug trace mem page-faults`, then `sudo debug trace mem off`.
- **A command can be traced from its start,** through `children` on the petal that launches it.
- **The log is no longer all or nothing.** The command-line flags still give everything, for tracing a boot.
- **Every log check in the kernel changes** from a global flag to the process's bits, or'd with the global flag. That is one more memory read on the paths that already test a global, and none on paths that don't log.
- **A hole is closed.** No process can switch on system-wide logging through its own meta cap.
- **An ordinary user can't read what they trace** until the log can be read inside Rose. They can still trace their own processes, which is harmless.

## Alternatives considered

- **Kernel flags and server log levels together.** A server-side interface, say `Common.Traceable`, would cover what servers log themselves. But every server would have to serve it, and the kernel flags are useful without it. It is left as a follow-up (see "Not covered").
- **Everything under `sudo`.** This was rejected: tracing your own command is part of developing it, and your bank already gives you more authority than this.
- **The `observe` category for the system tracer.** This was rejected: a trace shows the data of every user's calls to a server, which seeing the process table doesn't.
- **Flags held by the holder of a process cap.** Process caps are scattered, and a system server's are held by init. The bank scope that ADR 0054 already applies is the authority that Rose has for "these are your processes".
- **A trace buffer read back by a command.** This is the better end state, but it needs kernel memory and a reader for every kind of event. The log lines exist today.
- **Keeping `Enable_Kernel_Debug`.** It would be a back door around section 2.

## Implementation

1. **Kernel:**
   - the trace word in the process entry, and each log check reading it;
   - `children` applied at process creation;
   - the `Process_Trace` kernel cap, endpoint 35;
   - the command-line flags as global bits;
   - meta endpoint 28 retired.
2. **IDL:** `Processes.Tracer`, `Processes.Observing.Trace`, and the three tracer roles, the system's in the category `debug`.
3. **`observe`:** it serves tracers, and init gives it the `Process_Trace` cap.
4. **Rights broker:** it holds the system tracer and grants it under `debug`; petal makes the session's and the user's tracers, as it makes the observers.
5. **The `trace` command,** the Rose Book's processes chapter, and a test-boot check. The check traces a command's calls through `children` on petal and finds them in the serial log, then traces mem's page faults under `sudo debug`.
6. **A follow-up issue** for server log levels.
