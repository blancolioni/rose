# 53. When files and directories were created and changed

- **Status:** Accepted
- **Date:** 2026-12-01
- **Related:** #1334 (this decision), #1331 (`Ada.Directories`), #1218 (`list` writes records), [ADR 0003](0003-directories-files-and-users.md) (a process for each file and directory), [ADR 0020](0020-clock.md) (the system clock), [ADR 0026](0026-commands-commit-their-own-versions.md) (versions), [ADR 0032](0032-replacing-a-running-process.md) (handover), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0047](0047-structured-files.md) (kinds), [ADR 0048](0048-records-and-views.md) (records)

## Context

Nothing in Rose records when a file or directory was made, or when it last changed. `Files.Directory` can give an entry's name, kind and size, and nothing else.

Three things need these times:

- **`Ada.Directories`** (#1331) has `Modification_Time`, for a name and for a search entry. Ported programs use it to decide what to rebuild or reload, and HAC's `HAT` package gives it to the programs it runs.
- **Listings.** `Core.Files.File_Info`, the record `list` writes (#1218), already expects to gain "the time an entry was changed, once directories know it".
- **People,** who want to know which of their files is the newest, or whether a file changed since they last looked.

Each file and each directory is its own process (ADR 0003). The file process holds the file's contents and its one version, so it sees every change and every commit. The directory sees none of them: it answers `Entry_Size` by asking the file. Neither process has a clock. Programs that need the time declare the `Time.Clock_Service` role, as `date` and `petal` do.

## Decision

### 1. Two times, as one interface that files and directories share

```ada
--  When a file or directory was created, and when it last changed.
interface Files.Timestamped is
   function Created return Core.Units.Time;
   --  When it was created.
   function Modified return Core.Units.Time;
   --  When it last changed (section 3). Created, if it never has.
end Files.Timestamped;

interface Files.File : Streams.Readable, Files.Timestamped is ...
interface Files.Directory : Common.Tree, Files.Timestamped is ...
```

- **Every file and every directory has both times,** so they belong to `Files.File` and `Files.Directory` themselves, not to a descendant that some servers give. A reader holding any view, `Directory` included, can read them: they tell a reader nothing that reading the contents twice wouldn't.
- **The type is `Core.Units.Time`,** nanoseconds since 1970-01-01 UTC, as `Time.Clock.Realtime` gives it and typed streams carry it.
- **0.5.0 isn't an update from 0.4.x** (ADR 0031, section 7, as amended), so `Files.File` and `Files.Directory` gain an ancestor and operations without being retired.

### 2. A directory gives its entries' times

```ada
interface Files.Directory : Common.Tree, Files.Timestamped is
   ...
   function Entry_Created (Index : Positive) return Core.Units.Time;
   function Entry_Modified (Index : Positive) return Core.Units.Time;
end Files.Directory;
```

- **A listing doesn't open each entry.** `Entry_Created` and `Entry_Modified` sit beside `Entry_Size`, and the directory answers them as it answers `Entry_Size`: by asking the entry's process. The directory keeps no copy, so there is one record of each time, kept where the changes happen.
- **A special file's times** are the times its entry was added, which the directory keeps. A special file is a stream, and a stream has no contents to have changed.

### 3. What changes a time

| Event | File | Its directory |
|---|---|---|
| `Create_File`, `Create_Directory`, `Add_Special_File`, linking a directory in | `Created` and `Modified` are now | `Modified` is now |
| A write through `Append` or `Rewrite` on the file itself | `Modified` is now | unchanged |
| A version's `Commit` (ADR 0026) | `Modified` is the time of the commit | unchanged |
| A write into a version, or its `Rollback` or release | unchanged | unchanged |
| `Rename`, `Delete_File`, `Delete_Directory` | (the file keeps its times) | `Modified` is now |
| `Make_Read_Only` (ADR 0036, section 8) | unchanged | unchanged |
| A handover to a new version of the program (ADR 0032) | unchanged: the times are part of the state | unchanged |
| A checkpoint, a restore, an update boot | unchanged: the times are in the process's memory | unchanged |

- **A file changes when what its readers see changes.** Writing into a version changes nothing that readers see until the commit, so the commit is the change. A version answers `Modified` with the time of the last write into it, or with the file's time if there has been none, so a command holding a version sees its own edits.
- **A directory changes when its entries change:** an entry added, removed or renamed. A file changing inside it doesn't change the directory. Something that wants to know whether anything below a directory changed walks it, as a backup would.
- **Copying makes a new file,** with its own times. `copy` creates the target, so the target's `Created` is when the copy was made.
- **No operation sets a time.** The times are the file's own record of what happened to it. If holders could set them, they would only be claims. An archiver that needs to restore times can ask for that later, as an interface that descends from `Files.Writable_File`.

### 4. The clock reaches every file and directory

- **The file and directory commands declare `Time.Clock_Service`.** A directory hands its clock to each file and directory it launches. Init hands its clock (ADR 0020) to the directories it launches.
- **So do the kinds' commands,** which take the file command's roles and arguments in the same order (ADR 0047, section 1). `Files.Kind_Table`'s package says so.
- **A file reads the clock once for each change** in the table above. A write already costs an invocation, and a reading costs one more. The resolution is a tick (10 ms), so two changes within a tick have the same time.
- **A file launched without a clock** records 0, the epoch, for both times. A listing shows that as unknown, and `Ada.Directories` raises `Use_Error`.
- **A time taken while `Realtime_Is_Trusted` is false is still recorded.** It may be wrong, as the clock is, and isn't marked.

### 5. Servers that don't make their files

- **isofs** gives each entry's recording date from the disc as both times, and its directories' dates likewise.
- **The host library** (`make test-host`) gives the host file's modification time as both times.
- **`null_stream`** and other servers that are given out as files but hold no contents give the time they were launched.

### 6. Listings and `Ada.Directories`

- **`Core.Files.File_Info` gains `Created` and `Modified`,** at its end, each defaulting to 0 (ADR 0048, section 4). `list` fills them from `Entry_Created` and `Entry_Modified`.
- **`Ada.Directories.Modification_Time`** (#1331) answers from `Modified` for a name, and from `Entry_Modified` for a search entry.

## Consequences

- **A program can ask when a file changed,** without a convention of its own, and `Ada.Directories` can be complete.
- **Listings can show and sort by time,** through the records they already write.
- **Every file and directory needs a clock,** which is one more role on the file, directory and kinds' commands. The clock server has to start before the first directory does.
- **A write costs one more invocation,** to read the clock.
- **The handover state of the file and directory commands gains the times.** These are fresh installs, so no old state has to be read.
- **`Modified` isn't strictly increasing.** `Clock_Admin.Set_Realtime` can move real time backwards, so a tool that orders changes by time can be fooled after the clock is set. That's also true on other systems.

## Alternatives considered

- **A time of last access.** On Rose this is worse than useless, for three reasons. Reading a file through a read-only view would change it, which breaks ADR 0036's "read-only all the way down". It would tell every holder of a file when someone else read it, which is information that the readers never chose to give. And every read would dirty a page of the file's process, which the next checkpoint then has to write. Unix systems mostly turn it off (`relatime`, `noatime`) for the last reason alone. What it's used for on Unix, such as cleaning up unused temporary files or noticing new mail, Rose does with banks and with signals.
- **A descendant interface, `Files.Timestamped_File`, that servers may give.** Kinds (ADR 0047) work like this, because a file's kind is an optional feature. Every file and directory has times, though, and a descendant for each kind's interface would mean a timestamped variant of each.
- **The directory keeps the times.** The directory doesn't see writes or commits, which the file process serves directly, so it would have to be told of each one. That's a call from a file to its directory, which deadlocks when the directory is calling the file.
- **Monotonic time.** It never goes backwards, but it means nothing to a person or another system, and an archive or a host can't compare against it.
- **A Unix-style change time,** for changes to the entry rather than the contents. Rose has no ownership or modes to change. Making a file read-only is the only such change, and it's recorded where it happens, in the directory.
- **Operations that set times,** for `touch -d` or unpacking an archive. Left for an interface descending from `Files.Writable_File`, when an archiver needs it (section 3).

## Implementation

1. IDL: `Files.Timestamped`; the new ancestor of `Files.File` and `Files.Directory`; `Entry_Created` and `Entry_Modified`; `Core.Files.File_Info`'s new fields.
2. The file command: `Time.Clock_Service`, the times, setting them on the changes in section 3, and the handover state.
3. The directory command: `Time.Clock_Service`, its own times, special entries' times, handing the clock to what it launches, and the handover state.
4. The kinds' commands (`records`): as the file command. `Files.Kind_Table`'s package comment.
5. Init: handing the clock to the directories it launches, once the clock is running.
6. isofs, the host library and `null_stream`, as section 5 says.
7. `list` (#1218): the new fields.
8. A self test: create, write, commit, rename and delete, and check each time against the table in section 3.
9. The Rose Book: `files.adoc`.
