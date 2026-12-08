# 61. Observing files and directories

- **Status:** Proposed
- **Date:** 2026-12-08
- **Related:** [ADR 0003](0003-directories-files-and-users.md) (a process for each file and directory), [ADR 0006](0006-signals.md) (signals and signal caps), [ADR 0010](0010-resources.md) (resources), [ADR 0026](0026-commands-commit-their-own-versions.md) (versions), [ADR 0032](0032-replacing-a-running-process.md) (handover), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0040](0040-package-state.md) (the null directory), [ADR 0042](0042-configuration-as-a-tree.md) (trees), [ADR 0048](0048-records-and-views.md) (records), [ADR 0053](0053-file-and-directory-times.md) (file and directory times), [ADR 0054](0054-observing-the-system.md) (observing processes, a different sense of the word)

## Context

A program that wants to know whether a file or directory changed has to ask again, and keep asking. `Files.Timestamped.Modified` (ADR 0053) says when something last changed, but only when the program asks.

Some programs need to know when it happens:

- **An editor** whose file is changed by another program should say so before its own save overwrites the change.
- **A listing that stays on screen,** in a terminal window or trellis's status, should change when the directory does.
- **A package cache** (ADR 0060) holds what it derived from files in `//library`, and has to know when they change.
- **The HTTP server** (#1441) can serve a page that follows a file as it grows.

Polling costs an invocation each time, whether or not anything changed, and it notices a change late.

Each file and each directory is its own process (ADR 0003), and that process sees every change to what it serves. The file process serves every write and every commit, and the directory process makes every change to its entries. So the process that serves a file or directory is the one to tell observers.

ADR 0006 already describes how a server tells a client that something happened. The client gives the server a signal cap for one of its own bits, and asks what changed when the bit is delivered. Its example is a terminal's size (section 2), and the timer works this way (section 7). This ADR uses the same pattern for files and directories, in interfaces that other things can implement later.

"Observer" in ADR 0054 means something else: a read-only view of processes and banks, for `ps` and `stats`. The two are unrelated. The names here are *Observable* and *Observation*, for the thing that changes and for one client's watch on it.

## Decision

### 1. Observable and Observation

```ada
--  Something that tells observers when it changes.
interface Common.Observable is
   function Observe (Signal : Capability) return interface Common.Observation;
   --  From now on, invoke Signal after each change (section 3). Signal
   --  should be a signal cap for one of the caller's own bits (ADR 0006,
   --  section 6). It fails if the object has as many observations as it
   --  keeps (section 4).
end Common.Observable;

--  One observer's watch on an Observable. Release ends it (ADR 0010).
interface Common.Observation : Common.Resource is
   function Take_Changes return Natural;
   --  How many changes there have been since the last call, or since
   --  Observe, and arm the observation again (section 3). 0 means none;
   --  any other count means at least one, as the object counts them.
end Common.Observation;
```

- **The two interfaces are in `Common`,** because nothing in them is about files. A text, a configuration tree or a surface can be made observable later in the same way.
- **An observation is a resource** (ADR 0010). Releasing it stops the signals, frees what the object keeps for it, and makes every cap to it fail.
- **The count promises only zero or not zero.** A file counts each write as a change, and a commit as one. A program that wants to know what changed reads the object again.

### 2. Files and directories are observable

```ada
interface Files.File : Streams.Readable, Files.Timestamped, Common.Observable is ...

interface Files.Directory : Common.Tree, Files.Timestamped, Common.Observable is
   ...
   function Observe_Entries
     (Signal : Capability) return interface Files.Directory_Observation;
   --  As Observe, with a list of the changes to the entries (section 5).
end Files.Directory;
```

- **Every file and every directory can be observed,** so `Common.Observable` is an ancestor of `Files.File` and `Files.Directory` themselves, not of a descendant that only some servers give. A version is a `Files.File` too, so it can be observed for the writes into it.
- **Any view can be observed,** a read-only `Files.Directory` included. An observation tells its holder only that something changed, which the holder could find out by reading again. Observing changes nothing that the object serves, so ADR 0036's "read-only all the way down" holds.
- **0.5.0 isn't an update from 0.4.x** (ADR 0031, section 7, as amended), so `Files.File` and `Files.Directory` gain an ancestor and an operation without being retired, as they did in ADR 0053.

### 3. What a change is, and when the signal comes

A change is what moves `Modified` (ADR 0053, section 3):

| Event | The file's observers | The directory's observers |
|---|---|---|
| A write through `Append` or `Rewrite` | a change | none |
| A version's `Commit` (ADR 0026) | a change to the file | none |
| A write into a version | a change to the version only | none |
| `Create_File`, `Create_Directory`, `Add_Special_File`, linking a directory in | (a new file has no observers) | `Added` |
| `Rename` | none | `Renamed` |
| `Delete_File`, `Delete_Directory` | none: the process ends (section 6) | `Removed` |
| `Make_Read_Only` (ADR 0036, section 8) | none | none |
| A handover, a checkpoint, a restore | none | none |

- **A directory's changes are to its own entries.** A file that changes inside it doesn't change the directory, as in ADR 0053. Observing isn't recursive: a program that watches a tree observes each directory and file in it that it cares about.
- **An observation is armed, or it has been signalled.** It starts armed. At a change, the object counts the change in every observation and invokes the signal cap of each armed one, which is then signalled. `Take_Changes` arms it again. So a program writing a file in many small pieces costs each observer one signal, not one for each write, until the observer asks.
- **The object sends to the signal cap without waiting,** with `Block` and `Create_Reply_Cap` turned off, as the timer does. A signal cap never waits, and its bit is kept until its process next receives, so the signal isn't lost. Any other cap given as Signal is sent to in the same way, and the signal is lost if its receiver isn't receiving. Giving the right cap is the observer's business, as it is for `Time.Timer.Set_Timer`.
- **The file or directory never waits for an observer.** Nothing an observer does can delay a write or an entry change.

### 4. Limits

- **An object keeps at most 16 observations.** `Observe` and `Observe_Entries` fail past that. Releasing an observation makes room.
- **An observation whose send fails is ended,** as if it had been released. That's how an object finds out that its observer's process has ended, including a transient process that a restore didn't bring back.
- **The limit is per object,** whoever made the observations (see Open questions).

### 5. A directory's list of changes

```ada
--  An observation of a directory that keeps the changes to its entries.
interface Files.Directory_Observation : Common.Observation is
   type Change_Kind is (Added, Removed, Renamed, Lost);
   function Change_Kind_Of (Index : Positive) return Change_Kind;
   function Change_Name (Index : Positive) return String;
   function Change_Old_Name (Index : Positive) return String;
   --  The changes that the last Take_Changes counted, in the order they
   --  were made, from 1 to its count. Change_Name is the entry's name,
   --  its new name for Renamed. Change_Old_Name is its old name, and
   --  fails for anything but Renamed. Lost means more changed than the
   --  observation kept: read the directory again.
end Files.Directory_Observation;
```

- **`Take_Changes` turns the pending changes into a list,** which the three functions read by index until the next `Take_Changes`. Its count is the length of the list.
- **Changes name entries, not indexes.** A tree's indexes are valid only while it doesn't change (ADR 0042), and a list of changes is about the tree changing.
- **An observation keeps at most 32 pending changes.** When a 33rd comes, the list is cut to 31 and ends in one `Lost`, and later changes are dropped until `Take_Changes`. A program that sees `Lost` reads the directory again with `Common.Tree`.
- **An observation made with `Observe` keeps no list.** It counts, as any other `Common.Observation` does. So a program that only wants to know whether something changed doesn't cost the directory a list.
- **The list is read with one invocation for each field,** in the same way as `Common.Tree` is read. Changes are few and the list is short. A descendant interface that gives the list as a stream of records can be added if that cost matters, and programs that hold it would use it (see Alternatives considered).

### 6. When the object goes away

- **A deleted file or directory sends no signal.** Its directory ends its process by destroying its bank, and the process doesn't run again. The observer's next `Take_Changes` fails.
- **A program that must know about a deletion observes the directory too,** which reports `Removed`.

### 7. Handover, checkpoint and restore

- **The observations are part of the handover state** (ADR 0032) of the file, records and directory commands: each one's identifier, signal cap, count, whether it is armed, and, for a directory, its pending list. The signal caps go across with the other named caps, so observers see no change.
- **A directory restored from a saved state has no caps** (ADR 0032, section 10), so it has no observations. An observer's next `Take_Changes` fails, and it observes again.
- **A checkpoint saves the observations with the rest of the process,** and saves the observer's signal bits (ADR 0006, section 1). A restore brings back both sides at the same moment, so an observer never hears of a change that the restore undid.

### 8. Servers that don't make their files

- **isofs** and the **host library** (`make test-host`) serve files that never change while they are served. They accept observations, keep them up to the limit, and never signal.
- **`null_stream`'s** null directory (ADR 0040, section 5) does the same.

### 9. Observing from a program

- **`Rose.Observing`,** in the user library, does the client's part. It takes one of the program's own bits, makes a signal cap for it with `Rose.System_Calls.Create_Signal_Cap`, calls `Observe` or `Observe_Entries`, and registers a handler with `Rose.Server.Set_Signal_Handler`. The handler calls `Take_Changes` and then the program's own procedure. The program needs the `Caps.Create_Signal` role.
- **A program hears of a change when it next receives** (ADR 0006, section 5). A program that waits in a call, such as an editor reading its terminal, hears of it when the call returns, unless the call is pausable.
- **`watch PATH`** observes a file or a directory and writes a record for each change until it is interrupted, so a person can see the changes as they happen and a pipe can act on them. Its record is `Core.Files.Change`:

```ada
type Change is record
   Kind     : Files.Directory_Observation.Change_Kind;
   Name     : String;
   Old_Name : String := "";
   Time     : Core.Units.Time := 0;
end record;
```

  For a file, each record is a change with the file's own name, and `Time` is its `Modified`. For a directory, `Time` is the directory's `Modified` after `Take_Changes`.

## Consequences

- **Programs can follow files and directories without polling,** and the object pays for an observer only when something changes.
- **Other things can become observable later,** such as a text, a configuration or a surface, with the same interfaces, and one client library serves them all.
- **Every file and directory process needs observation code,** in a library that the file, records and directory commands share. Their handover state grows.
- **More endpoints for the directory and file servers.** Counted from the IDL, the directory goes from about 39 endpoints to about 48, and the file from about 40 to about 44, against 64 (`Rose.Objects.Max_Process_Endpoints`).
- **A change costs one send for each armed observation.** A change that no one observes costs nothing more than it did.
- **An observer of a file isn't told when the file is deleted** (section 6).
- **A holder of a read-only view can use up an object's observations** (section 4), so that no one else can observe it until those are released.

## Alternatives considered

- **A listener interface that the object calls,** as `Devices.Pointer_Listener` is called. The file would wait for an observer it has no reason to trust, and one slow observer would delay every write. `Pointer_Listener` says it is to be retired for this reason.
- **A blocking `Wait_For_Change`,** held by the object as a deferred call (#1072). It costs the observer a waiting call for each thing it watches. A program can't watch a file and read its terminal at once without tasks. Signals arrive at any receive, whatever the program is waiting for.
- **A signal for each change, with no arming.** An observer of a file being written in small pieces would cost a send for each write, and learn nothing more, since signals merge.
- **The directory's list as a stream of records,** `Read_Changes return interface Streams.Reader`. One read would bring many changes. But the directory would have to serve readers, which it doesn't today, and a reader that is open at a handover would have to go across. A reader of changes would also either block when nothing has changed, which is what signals avoid, or end and somehow start again. Records are for the program that shows the changes, which is `watch` (section 9), as `stats` writes records from the observe server's typed calls (ADR 0054). It can still be added as a descendant of `Files.Directory_Observation`.
- **`Common.Observable` as an ancestor of `Files.Timestamped`.** That ties observing to times. Other things that become observable may have no times.
- **An observation that reports changes below the directory.** The directory would have to observe every entry, and every entry below that, which multiplies observations and sends. A program that needs a tree observes its parts.
- **The holder asks the object whether it has changed since a time.** That's polling, cheaper by one call.

## Open questions

- **Should the limit be per holder rather than per object?** The object can't tell holders apart, since caps are opaque and derived caps look the same. One answer is for each view that the directory gives out to have its own limit.
- **Should a file signal its observers when its directory deletes it?** The directory would have to ask the file before destroying its bank, which is one more call for each deletion.

## Implementation

1. IDL: `Common.Observable`, `Common.Observation`, `Files.Directory_Observation`, the new ancestor of `Files.File` and `Files.Directory`, `Observe_Entries`, `Core.Files.Change`, and the new lines in `endpoint-ids.txt`.
2. A library of observations, shared by the file, records and directory commands: observing, counting a change, arming, sending, ending on a failed send, release, the pending list, and the handover state.
3. The file and records commands: counting a change in `File_Store.Touch`, for the file and for its version.
4. The directory command: `Added`, `Removed` and `Renamed` at each change to its entries, and `Observe_Entries`.
5. isofs, the host library and `null_stream`, as section 8 says.
6. `Rose.Observing` in the user library.
7. A self test: observe a file, write to it and commit a version, and check the signals and counts. Observe a directory, create, rename and delete in it, and fill its list until `Lost`. Release an observation, and end an observer's process, and check that the object drops them.
8. `watch`.
9. The Rose Book: `files.adoc`.
