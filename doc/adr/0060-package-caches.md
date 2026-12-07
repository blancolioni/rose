# 60. Package caches, and package state by name

- **Status:** Proposed
- **Date:** 2026-12-07
- **Related:** #1488 (this decision), #1481 and #1486 (Leander, whose compiled `.skix` images are the first cache), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0040](0040-package-state.md) (package state), [ADR 0042](0042-configuration-as-a-tree.md) (configuration, whose section 7 reserves `settings`), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0056](0056-ada-directories.md) (Ada.Directories)

## Context

Some programs keep things that they can compute again, to save computing them on every run. A compiler keeps object files, and Leander keeps the `.skix` image it compiles from each Haskell source (#1486). Today Leander writes each image beside its source. On Rose that fails in a read-only directory such as `//library`, and elsewhere it mixes the program's files with the user's.

ADR 0040 already gives each package a private writable directory, `home/package-state/<package>`, through the `Files.Package_State` role, and lists a cache among its uses. Two things are still missing.

- **Nothing tells a cache from the rest of package state.** Saves, history and settings are the user's data: losing them loses work. A cache can be deleted at any time and nothing is lost but time. The user, and the uninstaller (ADR 0040, section 7), can't tell which is which.
- **A program can't reach its package state by name.** The run-time system opens files by name (ADR 0045) and Ada.Directories resolves names the same way (ADR 0056), but its table of names holds only `.`, the current directory, and what the program adds itself. A ported program that keeps a cache would need Rose-specific code to find it.

### What exists today

- **The generated main hands every role member to the run-time system by name** (ADR 0045, section 6), through `Rose.Command_Line.Launch.Use_Role`. `Rose.Paths.Use_Role` keeps the current-directory roles and `Files.Named_Directories`, and ignores the rest, including `Files.Package_State`.
- **`Rose.Paths` looks up `//name` in its own table first,** then through `Files.Named_Directories`, if the command has that role. A program adds to the table with `Rose.Paths.Add_Name`.
- **Petal binds `Files.Package_State`** to `home/package-state/<package>`, and creates it the first time. A launcher that doesn't hold the user's home gives the null directory (ADR 0040, section 4).
- **ADR 0042 reserves `settings`** in every package's state directory, for the `Rose.Configuration` library.

## Decision

### 1. `cache` is reserved in every package's state directory

- **`home/package-state/<package>/cache` holds what the package can compute again,** and nothing else. The rest of the package's state directory is the program's own, as before, except for `settings` (ADR 0042, section 7).
- **A program must cope with an empty cache, or none.** Anything it needs from the cache it can compute again. A program that finds the cache empty does the work and, if it can, writes the result back.
- **A program must cope with a cache it can't use.** An entry may have been written by an earlier version of the package, or by another command of the package, in a format that has changed since. The program checks what it reads, for example against a version stamp or the source's modification time, and treats an entry it can't use as missing.
- **Anyone who holds the package state can delete the cache without asking:** the user, the uninstaller, and a cleanup command if there is one later. The uninstaller removes it even when it keeps the rest of the package state (ADR 0040, section 7).

### 2. The run-time system names package state `//state` and the cache `//cache`

- **`Rose.Paths.Use_Role` keeps `Files.Package_State`.** It adds the directory to the table of names as `state`, so `//state/history` is a file in the package's state directory.
- **`//cache` is the `cache` directory in `//state`.** `Rose.Paths` creates it the first time a path that starts with `//cache` is resolved, if there isn't one, as `Ada.Directories.Create_Directory` does (ADR 0056). That makes the entry at once, so it exists even if the program then fails.
- **The directory is created on first use, not at launch.** A command that declares `Files.Package_State` for its saves never gets a `cache` directory it doesn't use.
- **With the null directory there is no cache.** Creating `cache` in the null directory fails (ADR 0040, section 5), and every path under `//cache` raises `Name_Error`, as for any name that isn't there. A program that copes with a missing cache (section 1) carries on without one.
- **Both names keep the view of the role,** which is a `Writable_Directory`, so a program can create, replace and delete files under either (ADR 0036).
- **The names can be replaced.** A program that adds `state` or `cache` itself with `Add_Name` replaces the run-time system's entry, as for any name already in the table.

### 3. A program reaches its cache with plain Ada

A program that declares `Files.Package_State` uses `//cache` with `Ada.Text_IO`, `Ada.Streams.Stream_IO` and `Ada.Directories`, and needs no Rose-specific code:

```ada
Ada.Directories.Create_Path ("//cache/images");
Ada.Streams.Stream_IO.Create
  (File, Ada.Streams.Stream_IO.Out_File, "//cache/images/prelude.skix");
```

Leander writes its compiled images under `//cache` instead of beside their sources (#1486).

### 4. The command line

- **`--help` shows `Package_State`** and what it is bound to, as ADR 0040, section 1, says. It doesn't list `//cache` separately: the cache is part of package state, and the role is the authority.
- **The user can bind the role to another directory** (ADR 0040, section 3), and the program's cache follows it. A test can start from an empty cache this way.

## Consequences

- **Ported programs keep their caches with portable code.** A program that takes a cache directory as a setting or an option can be given `//cache`.
- **The user can see which of a package's data is disposable,** and can get space back by deleting caches, with no risk to saves or settings.
- **A cache is ordinary files in the user's home.** It is charged to the user's bank (ADR 0014), checkpointed like any other file, and copied in a backup unless the backup leaves `cache` out.
- **The package is the cache's boundary, as for package state.** Every command of a package shares its cache, so the commands must agree on what it holds. A command of another package can't see it.
- **Two processes of a package can write the same entry at once.** Each file is committed whole when it is closed (ADR 0045, section 5), so a reader never sees half an entry. The last to commit wins, which is harmless because either entry can be computed again.
- **`state` and `cache` become names that the run-time system gives,** beside `.`. Petal's table has neither, so they don't shadow a name that petal gives.
- **No new role and no interface change,** so nothing changes in petal's binding, the user server or auth.

## Alternatives considered

- **A separate `Cache_Directory` role, outside `home`,** one directory per user per command (the first proposal in #1488). ADR 0040 rejected both parts for package state: a directory beside `home` hides the user's own data from them, and one directory per command stops a package's commands from sharing, and loses the data when a command is renamed. Neither reason is different for a cache.
- **A cache beside each source,** as Leander does on other systems. It fails in read-only directories such as `//library`, and it puts the program's files among the user's.
- **The program finds its cache through its own Rose code,** with `Add_Name` or the role's client. Every ported program would need that code, which is what section 2 avoids.
- **`//package-state` for the state directory,** to match its name in the home directory. `//state` is shorter, and within a program there is only one package's state to name.
- **Creating `cache` when the command starts.** It would create a directory for every command with package state, including those that only keep saves.
- **No name for the state directory, only `//cache`.** A program that keeps history or saves would still need Rose-specific code for them, which is the same gap.

## Open questions

- **Leaving `cache` out of listings and backups.** ADR 0040 asks whether a directory should be able to carry a "not listed by default" property. A cache is the clearest case for one, and for a "not backed up" property too.
- **Limits.** A cache can grow without bound. Should a package's cache be able to have a quota of its own, or should the run-time system empty it beyond some size?
- **Emptying caches on update.** When a package is updated, its old cache may no longer be usable. Section 1 makes the program responsible for noticing, but the updater could empty the cache, which would make that check a second line of defence.

## Implementation

1. `Rose.Paths.Use_Role` keeps `Files.Package_State`, and adds it to the table as `state`.
2. `Rose.Paths` resolves `//cache` to `state/cache`, creating it on first use, or raising `Name_Error` when it can't be created.
3. The host library (`--target host`) gives `//state` and `//cache` directories of its own, so that a program built for the host finds them too (#1101).
4. A test command that writes an entry to `//cache`, reads it back on a later run, and carries on after the cache has been deleted. It also checks that `//cache` raises `Name_Error` when the role is bound to the null directory.
5. The uninstaller removes `cache` even when it keeps the rest of the package state.
6. The Rose Book: `files.adoc` and `programs.adoc`, where they describe package state and the table of names.
7. Leander uses `//cache` for its images (#1486).
