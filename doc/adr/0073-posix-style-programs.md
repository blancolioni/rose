# 73. POSIX-style programs

- **Status:** Accepted
- **Date:** 2026-12-20
- **Related:** #1888 (the tracking issue), #1890 (this ADR), #1891 to #1896 (the pieces), #1889 (GCC on Rose), #524 (transient processes), #1622 (`Stop`), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed commands), [ADR 0006](0006-signals.md) (signals), [ADR 0009](0009-files-open-readers.md) (files open readers), [ADR 0015](0015-process-ownership.md) (process ownership), [ADR 0026](0026-commands-commit-their-own-versions.md) (versions), [ADR 0029](0029-installed-capabilities.md) (installed caps), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0037](0037-ada-command-line.md) (`Ada.Command_Line`), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0053](0053-file-and-directory-times.md) (file times), [ADR 0055](0055-pipes.md) (pipes), [ADR 0056](0056-ada-directories.md) (`Ada.Directories`)

## Context

Most software worth porting to Rose is written in C for Unix: GCC, binutils and the GNAT tools are, and so is TinyCC, which #1896 brings first. Such a program expects things that Rose deliberately doesn't have:

| A POSIX program expects | Rose has |
|---|---|
| A C library | None. The userland run-time system is Ada; `start.c` calls the main and then `exit`. |
| `argc`, `argv` and an environment | Typed arguments, bound by the shell from the command's signature, and at most one `String_List` of words (ADR 0037). No environment, on purpose. |
| One file namespace, from `/` | Directory caps. Names start from the granted directory or from a `//name` in a table; `/path` is refused (ADR 0045, ADR 0056). |
| Descriptors, with `read`, `write` and `lseek` | Readers and writers opened from files (ADR 0009). A file opens a `Seekable_Reader`; a writer only rewrites or appends. Writes go to a version that is committed (ADR 0026). |
| `fork`, `exec`, `waitpid` | `Launch` caps. A command's call is its whole run, and its reply says that it ended (ADR 0002, ADR 0055). The reply says whether it failed, but has no number for its caller (ADR 0037, section 5). |
| Signals | `Interrupt`, `Terminate`, `Stop` and `Restored`, and bits that belong to the process (ADR 0006). |
| User ids and permission bits | Users (ADR 0003), and rights that are the type of a directory's view (ADR 0036). |
| `/tmp` | Nothing. |

What Rose has that helps:

- **A command can return results** in its reply: data words, strings and caps (`Rose.Command_Line.Launch`).
- **A runner that waits in a launcher's place.** ADR 0055's `stage` makes a command's call for petal and holds the result until `Wait` asks for it, because a process can wait for only one reply at a time. (Since #1969 the runner is a task in petal, which makes the call as an open call, ADR 0043.)
- **Transient processes** (#524), which no checkpoint saves: a large heap costs nothing at a checkpoint, and the 32 MB limit on dirty pages between checkpoints doesn't fill up.
- **Installed caps** (ADR 0029): a program's own files and the other programs it runs, which the installer binds once.
- **Room for caps.** A process can hold up to 16,127 caps (ADR 0023, amended by #1465). The limit of 128 in #1199 is on the endpoints that a process serves, which for a C program is one: its command endpoint.

## Decision

### 1. POSIX is a library in each program

A POSIX program is linked with newlib (#1892), and with a system layer that maps POSIX calls onto the caps the program holds. Newlib leaves that layer to each port. Rose's is `Rose.POSIX`, written in Ada with the userland run-time system, and it calls the clients that idle generates, as any command does.

- **Nothing runs in the kernel or in a server for POSIX's sake.** A POSIX call is the program using its own caps. It can do nothing that an Ada command holding the same caps couldn't.
- **Ada, not C, for the system layer,** because the clients, the decoding of a launch and the rules for files (ADR 0045, ADR 0056) are already Ada. A POSIX program is launched exactly as any other command is. The cost is the run-time system in each binary.

### 2. A POSIX program is a command

A POSIX program has an IDL declaration, and idle generates its main, as for any command (ADR 0002). The `POSIX` aspect makes the generated main set up `Rose.POSIX` (sections 3 to 6, 10), call C's `main (argc, argv, envp)`, and reply with its status (section 7).

```ada
command Tcc.Tcc
  : Streams.Standard_IO,
    Files.Current_Writable_Directory,
    Files.Named_Directories,
    Time.Clock_Service
  with Summary => "Compile C programs.",
       POSIX
is
   Include : in Files.Directory
     with Installed => "include", Mount => "/usr/include";
   Library : in Files.Directory
     with Installed => "library", Mount => "/usr/lib/tcc";
   Environment : String := "";
   Arguments   : String_List;
end Tcc.Tcc;
```

- **The declaration lists what the program can reach,** as for every command: its roles, its installed directories with where it sees them (section 3), and the programs it runs (section 4). `--help` shows them all. A fixed declaration for every POSIX program couldn't say any of that.
- **Petal passes the words as they are typed.** A POSIX program parses its own options, so petal binds none from the signature. Every word after the command's name goes into `Arguments`, except redirections and `|`. Roles and installed arguments are bound as for any command.
- **`argv[0]` is the last part of the command's name, in lower case** (`tcc`). A program that finds its own files from `argv[0]`, as GCC's driver does, is configured with fixed paths instead (section 4).
- **The launch buffer holds the arguments and the environment together,** in 4,096 bytes (`Max_Buffer_Length`). #1894 measures what GCC's driver sends to `cc1`, and raises the size if it needs to.

### 3. Paths: a table of mounts over the granted directories

`Rose.POSIX` keeps a table from absolute paths to directory caps. A path resolves through the longest entry that is a prefix of it.

- **`/name` for each name of `Files.Named_Directories`,** looked up the first time it's used: `/home`, `/system`, `/library`. These are read-only, as ADR 0045, section 3, says.
- **The current directory, at its own path.** Petal sends the path as `PWD` (section 10), such as `/home/docs`, and the library mounts the role's cap there, with the rights the role grants. So `/home/docs/a.c` can be written, and `/home/notes/b.c` only read.
- **Each directory argument with a `Mount` aspect,** at that path, such as an installed `/usr/include`.
- **`/tmp`,** when the program has one (section 6).
- **`/` is read-only,** and lists the top names of the table.

How names resolve:

- **Relative paths start from the working directory,** which starts as the current directory. `chdir` moves it anywhere in the table, as `Set_Directory` does in ADR 0056, section 2, and `getcwd` returns its full path.
- **`..` is resolved against the full path,** as ADR 0056 resolves it. It stops at `/`, so it can leave a mount, as it can in Unix, but only into the table.
- **`//name` is the same as `/name`.** POSIX leaves a leading `//` to the implementation, so a name typed as petal writes it works too.
- **A path outside the table doesn't exist** (`ENOENT`). A program can't name what it wasn't given.
- **There are no links.** `link`, `symlink` and `readlink` fail with `ENOSYS`. `rename` works within one directory (ADR 0056, section 5); between two it fails with `EXDEV`, which portable programs already handle by copying.

The names mean what they mean at petal, with one slash fewer: a compiler's message about `/home/docs/a.c` names a file that the user can find.

### 4. Installation: fixed paths, and programs by cap

- **A program's own files are installed caps** (ADR 0029), mounted at the paths it was configured with (`--prefix=/usr`). Nothing searches for them.
- **The programs it runs are installed `Launch` caps,** each with the name it is run by:

  ```ada
  Assembler : in Processes.Launch
    with Installed => "binutils:as", Program => "as";
  ```

- **`posix_spawn` looks a program up by the last part of its path,** in the table of these caps. A name that isn't there fails with `ENOENT`. `PATH` is never searched. A compiler driver can run `as`, `ld` and `cc1`, because it was installed with them, and nothing else.

### 5. Descriptors are caps that the library holds

`Rose.POSIX` keeps a table of descriptors. Each entry holds the caps for one open file, and `dup` and `dup2` share an entry.

- **0, 1 and 2 are the standard streams** that the command was launched with.
- **Opening a file to read** opens a `Seekable_Reader` (ADR 0009), so `lseek` is `Seek`. `opendir` reads a directory's entries once, as ADR 0056, section 4, searches.
- **Opening a file to write** makes a version (ADR 0026), and `close` commits it, as `Ada.Text_IO` does (ADR 0045, section 5). `O_TRUNC` rewrites the version, and `O_APPEND` appends to it.
- **A file written at positions** is kept in the program's memory, and written to its version, in order, before the commit. Compilers write small files, and a transient process's memory costs nothing at a checkpoint. A file interface for writes at a position is a later change, if a program needs to write large files that way.
- **Ending normally commits the files that are still open.** `exit`, `_exit` and a return from `main` commit them, since a POSIX program expects its writes to be kept. An ending by a signal or a fault releases each version without a commit, so the file is left as it was. Unix would keep what had been written so far, but a half-written object file that `make` takes to be up to date is a worse result.
- **`pipe` launches a `pipe`** (ADR 0055, section 1) in the program's own bank, through an installed `Launch` cap, as any program is run (section 4).
- **`OPEN_MAX` is 1,024,** `FD_SETSIZE`. An open file costs one or two caps.

### 6. A temporary directory for each run

- **A program that needs `/tmp` says so,** with the aspect `Temporary`. Its launcher makes an empty writable directory in the bank the program runs in. When the program ends its bank goes, and the directory goes with it.
- **A child shares its parent's `/tmp`.** `posix_spawn` passes the parent's (section 7), so `gcc`, `cc1` and `as` all see the same temporary files.
- **`TMPDIR` is `/tmp`** when there is one.
- **How the directory is made** is #1893's: it needs a directory that belongs to no parent, launched against a bank.

### 7. Running a program: `posix_spawn`, a runner, and an exit status

`posix_spawn`:

1. **Finds the `Launch` cap** for the program (section 4).
2. **Launches the program as a command,** against a sub-bank of the caller's own (ADR 0015), so that destroying the sub-bank ends the child and whatever it launched.
3. **Applies the file actions** (`dup2`, `open`, `close`) to choose the caps for the child's standard streams.
4. **Sends `argv`, `envp`, `PWD` and the roles:** the parent's working directory, with the rights of its mount, as the child's current directory; its `Files.Named_Directories`; its `/tmp`; and its clock.
5. **Has a runner make the call** (ADR 0055, section 2), and returns. The process can wait for only one reply at a time, and `posix_spawn` mustn't wait for the child to end. The runner is run through an installed `Launch` cap, which every program that spawns holds.

Waiting:

- **The runner signals the program when the child ends,** with a signal cap for one of the program's own bits (ADR 0006, sections 2 and 6), which is Rose's `SIGCHLD`.
- **`waitpid` for one child calls the runner's `Wait`,** a pausable call (ADR 0006, section 5), so other signals are still handled while it waits.
- **`waitpid (-1)`, and `WNOHANG`,** ask each runner whether its child has ended, which doesn't wait, and otherwise wait for the signal.

The exit status:

- **The reply carries the status as a data word.** This amends ADR 0037, section 5, for every command: `Fail` sends the status in a word as well as in its message, and `Complete` means 0. Petal goes on reporting the message and nothing else, and it fails a POSIX command whose status isn't 0, as ADR 0037 already says.
- **`exit (n)` reports `n` modulo 256,** as POSIX does.
- **A child ended by a signal** is reported as signalled. A call that fails with `Interrupted` is `SIGINT`, and one that fails with `Closed`, because the child was killed or faulted, is `SIGKILL`. A child that ends itself by a signal's default action (`SIGPIPE`, `abort`) replies with the signal instead of a status.

Processes and their numbers:

- **`getpid` is the kernel's id for the process,** and `posix_spawn` gives the child's, which the runner reports. #1891 adds the query.
- **`kill` reaches only the program's own children.** `SIGINT` invokes the child's `Interrupt` cap (`Launch_Command_With_Interrupt`), `SIGTERM` its `Terminate` cap, and `SIGKILL` destroys its sub-bank. The `Terminate` cap needs the child's `Process_Control`, which a command's launch doesn't give yet, and #1891 adds. Any other signal fails with `EINVAL`.

What isn't provided:

- **No `fork` and no `vfork`.** A forked child would hold every cap its parent held, with no one choosing to give them, which undoes what Rose's launches are for. Almost every `fork` is followed by an `exec`, and `posix_spawn` does what the pair does. libiberty's `pex`, which GCC's driver uses, and GNU make can both use `posix_spawn`. A program that needs `fork` for more than that is not ported.
- **No `exec` that replaces the program.** It fails with `ENOSYS`.
- **`system` and `popen` need a shell,** and Rose has no POSIX shell to run. They fail with `ENOENT` until one is installed with the program.

### 8. Signals

| POSIX | Rose |
|---|---|
| `SIGINT` | `Interrupt` |
| `SIGTERM` | `Terminate` |
| `SIGTSTP` | `Stop`, once #1622 makes it |
| `SIGCHLD` | the bit a runner signals (section 7) |
| `SIGALRM` | a bit that the timer signals, for `alarm` |
| `SIGKILL` | destroying the bank (section 7) |
| `SIGPIPE` | a write to a pipe whose reader has gone |
| any other | accepted, never sent |

- **A handler runs between calls, never between two C statements.** It runs when a blocking call comes back `Interrupted` or `Signalled`, or at the library's next call, which first takes what is pending (`Take_Interrupt` for `Interrupt`). A blocking `read`, `write` or `waitpid` that a handled `SIGINT` cuts short fails with `EINTR`, as POSIX does without `SA_RESTART`.
- **`SIG_DFL` and `SIG_IGN` set the named signal's state in the kernel:** default, handled or ignored (ADR 0006, as amended by #1663). `SIGTERM` can't be ignored, as `Terminate` can't.
- **`SIGPIPE`:** a write fails with `EPIPE`, and by default the library then ends the program as signalled by `SIGPIPE`. Petal doesn't report that failure, as ADR 0055, section 4, says of a closed pipe. With `SIG_IGN`, the write fails with `EPIPE` and nothing else.
- **Other signals can have handlers,** which never run. Programs such as GCC's driver install handlers for `SIGHUP` and `SIGQUIT` to remove their temporary files, and must not fail for it.
- **Faults have no handlers.** A fault ends the process as it ends any other.

### 9. Users, times and permissions

- **Every POSIX program sees one user number,** 1000, from `getuid`, `geteuid`, `getgid` and `getegid`, and owns every file it can see. Rights come from caps, not from users, so the number decides nothing. `getpwuid` gives `USER` and `HOME` (section 10). `setuid` and the like fail with `EPERM`.
- **`stat` gives what ADR 0053 records.** `st_mtime` is the entry's modification time, and so are `st_ctime` and `st_atime`. `st_nlink` is 1, `st_dev` is the mount's place in the table, and `st_ino` is the entry's id in its directory.
- **The permission bits are the view's rights.** Through a writable view a file is `0644` and a directory `0755`. Through a read-only view they are `0444` and `0555`. `access` answers from the same rights.
- **`chmod` succeeds and changes nothing.** Rose has no mode to keep, and a program is run through a `Launch` cap, never because a file is executable, so a linker that marks its output executable needs nothing. `chown` fails with `EPERM`. `umask` is kept, and has no effect.
- **The time is the clock's** (ADR 0020), through `Time.Clock_Service`, for `time`, `gettimeofday` and `clock_gettime`.

### 10. The environment is the program's own

- **It starts from the `Environment` argument:** `NAME=value` lines. `setenv` changes the program's copy, and nothing else.
- **It gives no authority.** A name in it reaches only what the program's caps reach.
- **Petal sends `HOME=/home`, `PWD`, `USER`, and `TMPDIR` when there is a `/tmp`,** and nothing else. `PATH` is unset, since nothing searches it.
- **`posix_spawn` sends `envp` as it is given.**

### 11. POSIX programs are transient

The `POSIX` aspect makes a command transient (#524).

- **A compiler's heap is never saved.** `cc1` can make tens of megabytes of pages dirty, and the limit between checkpoints is 32 MB.
- **A restore ends a run.** The caller's call fails, and `make` runs the step again.
- **So a POSIX program can't be a persistent server.** That is not in this decision.

### 12. Not in this decision

Threads, sockets, `mmap` of files, `dlopen`, `select` and `poll` over more than one stream, `termios` beyond `isatty`, job control, and locales.

## Consequences

- **tcc needs sections 1 to 5 and 9 to 11.** It runs no other program. GCC's driver needs sections 6 and 7 too.
- **Every POSIX program carries the Ada run-time system and newlib,** so each is larger than it would be on Unix.
- **Every command's failure reply carries its status as a word** (section 7). Commands in Ada don't change, and petal doesn't either.
- **ADR 0055's runner is used by programs other than petal,** so it is installed for them.
- **A POSIX program has no authority that an Ada command with the same caps lacks.** Its declaration lists everything it can reach, and the user sees it in `--help`.
- **Some POSIX programs won't port:** those that need `fork`, a shell, or files beyond their mounts.

## Alternatives considered

- **A POSIX server,** which every POSIX call goes through. It would have to hold the authority of every program it serves, and each call would cost one more invocation. A library holds only what its own program was given.
- **One namespace that every POSIX program shares,** from `/`. It would give every program everything under it. The table of mounts gives each one what it was granted.
- **`fork`.** See section 7.
- **Exit statuses kept in the kernel or in `mem`,** read through `Process_Control`. The command's reply already says when it ended, and a runner already waits in its launcher's place. A second way would need state to be kept for each ended process until someone read it.
- **A system layer in C,** with clients that idle generates for C. It would be a second way to launch a program, and idle has no C target.
- **One declaration for every POSIX program.** It couldn't list each program's installed files and programs, so `--help` couldn't show them, and the installer couldn't bind them.

## Open questions

- **How a user at petal sets an environment variable** for one command.
- **Whether `posix_spawn` should run a runner in the program's own process,** as a user-level thread, once a process can wait for more than one reply.

## Implementation

| Issue | What |
|---|---|
| #1891 | The status word in a failure reply; the runner's query for whether its child has ended; the child's process id; `Process_Control` from a command's launch |
| #1892 | newlib, and `Rose.POSIX`'s system layer |
| #1893 | The table of mounts, descriptors, `stat`, and the temporary directory |
| #1894 | The `POSIX`, `Mount`, `Program` and `Temporary` aspects in idle; `posix_spawn`, waiting and signals |
| #1895 | Building on Linux and installing on Rose |
| #1896 | tcc |
