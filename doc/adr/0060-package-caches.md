# 60. Package state by name, over the package's library, with a cache

- **Status:** Proposed
- **Date:** 2026-12-07
- **Related:** #1488 (this decision), #1481, #1483 and #1486 (Leander, whose Prelude is the first library file a user can override, and whose compiled `.skix` images are the first cache), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0040](0040-package-state.md) (package state), [ADR 0042](0042-configuration-as-a-tree.md) (configuration, whose section 7 reserves `settings` and layers overrides over defaults), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0056](0056-ada-directories.md) (Ada.Directories)

## Context

A package can come with files that it reads at run time. Leander comes with its Prelude, `Prelude.hs`, and other Haskell modules. Those are installed in the library directory (ADR 0050), which is the same for every user and which nobody can change. A user who wants a different Prelude, or an extra module that the package looks for in the same place, has nowhere to put it where the package will find it.

Some programs also keep things that they can compute again, to save computing them on every run. A compiler keeps object files, and Leander keeps the `.skix` image it compiles from each Haskell source (#1486). Today Leander writes each image beside its source. On Rose that fails in a read-only directory such as `//library`, and elsewhere it mixes the program's files with the user's.

ADR 0040 already gives each package a private writable directory, `home/package-state/<package>`, through the `Files.Package_State` role, and lists a cache among its uses. Three things are still missing.

- **A package's state and its library are separate.** The program has to know about both, and decide for itself which one wins when a file is in both.
- **Nothing tells a cache from the rest of package state.** Saves, history and settings are the user's data: losing them loses work. A cache can be deleted at any time and nothing is lost but time. The user, and the uninstaller (ADR 0040, section 7), can't tell which is which.
- **A program can't reach its package state by name.** The run-time system opens files by name (ADR 0045), and Ada.Directories resolves names the same way (ADR 0056). But its table of names holds only `.`, the current directory, and what the program adds itself. A ported program that keeps a cache or reads its own data files would need Rose-specific code to find them.

Plan 9 solves the first of these with union directories: a process binds several directories at one name, and a lookup there tries each in turn. Rose already has what makes that work, a table of names for each process, in `Rose.Paths`. ADR 0042 does the same for one case, with a package's settings overrides layered over its installed defaults.

### What exists today

- **The generated main hands every role member to the run-time system by name** (ADR 0045, section 6), through `Rose.Command_Line.Launch.Use_Role`. `Rose.Paths.Use_Role` keeps the current-directory roles and `Files.Named_Directories`, and ignores the rest, including `Files.Package_State`.
- **`Rose.Paths` looks up `//name` in its own table first,** then through `Files.Named_Directories`, if the command has that role. A program adds to the table with `Rose.Paths.Add_Name`.
- **Petal binds `Files.Package_State`** to `home/package-state/<package>`, and creates it the first time. A launcher that doesn't hold the user's home gives the null directory (ADR 0040, section 4).
- **Petal names the library `//library`** (ADR 0050, section 4). It is read-only all the way down, and a command reaches it only through `Files.Named_Directories`, which gives every named directory at once.
- **ADR 0042 reserves `settings`** in every package's state directory, for the `Rose.Configuration` library.

## Decision

### 1. A `Package_Library` role

```ada
role Files.Package_Library : Files.Directory;
```

- **Petal binds it to the package's directory in the library,** `library/<package>`, with the package's name in the file naming convention that ADR 0040, section 2, uses for package state. The package `Language.Leander` has `//library/language-leander`, beside `home/package-state/language-leander`.
- **It is read-only,** as everything in the library is (ADR 0050, section 3).
- **A package with nothing in the library gets the null directory** (ADR 0040, section 5), never the null cap, so a command never has to check for one. So does a command launched by something that doesn't hold the library.
- **It's a public role, with no category** (ADR 0021), as `Package_State` is. It gives the command only what every user can already read.
- **The install list puts a package's library files in `library/<package>`** (ADR 0050, section 2).

A command that reads its installed files declares `Package_Library`. One that also keeps state declares `Package_State` too. Each role is visible in the command's IDL and in `--help`, so nothing that the command can reach is hidden (ADR 0029).

### 2. `cache` is reserved in every package's state directory

- **`home/package-state/<package>/cache` holds what the package can compute again,** and nothing else. The rest of the package's state directory is the program's own, as before, except for `settings` (ADR 0042, section 7).
- **A program must cope with an empty cache, or none.** Anything it needs from the cache it can compute again. A program that finds the cache empty does the work and, if it can, writes the result back.
- **A program must cope with a cache it can't use.** An entry may have been written by an earlier version of the package, or by another command of the package, in a format that has changed since. The program checks what it reads, for example against a version stamp or its source's modification time, and treats an entry it can't use as missing.
- **Anyone who holds the package state can delete the cache without asking:** the user, the uninstaller, and a cleanup command if there is one later. The uninstaller removes it even when it keeps the rest of the package state (ADR 0040, section 7).
- **The library has no cache.** The installer refuses a `cache` directory in `library/<package>`.

### 3. `//state` is the package state over the package's library

`Rose.Paths.Use_Role` keeps `Files.Package_State` and `Files.Package_Library`, and names the two together `//state`, with the package state on top and the library below.

- **A path is looked up a segment at a time, in both layers, top first.** `//state/modules/Prelude.hs` is the user's `home/package-state/<package>/modules/Prelude.hs` if there is one, and otherwise the library's `library/<package>/modules/Prelude.hs`. A directory that is in both layers is merged in the same way, all the way down. This is where it differs from a Plan 9 union, which merges only the directory at the name and takes `modules` from whichever layer has it first.
- **The top layer hides what is below it.** A file in the top layer hides any entry of the same name in the library. A directory in the top layer hides a file of the same name in the library.
- **A directory lists the entries of both layers,** each name once, with the top layer's where both have it.
- **What a program writes goes to the top layer:**
  - `Create`, and `Open` with `Out_File`, of a name that is only in the library write a new file in the top layer, which then hides the library's. Neither needs what the library's file holds, so nothing is copied.
  - The directories on its path that are only in the library are created in the top layer first.
  - `Open` with `Append_File` of a name that is only in the library raises `Use_Error`. Appending would mean copying the library's file into the top layer without saying so. A program that wants to change a library file copies it first.
- **Deleting and renaming are for the top layer's entries only.** Deleting the user's file shows the library's again. Deleting or renaming a name that is only in the library raises `Use_Error`, as it would in the library itself.
- **Either layer can be missing.** With only `Package_Library`, or with `Package_State` bound to the null directory, `//state` is the library alone, and every change raises `Use_Error`. With only `Package_State`, or with `Package_Library` bound to the null directory, `//state` is the package state alone, as ADR 0040 has it.
- **A name in `//state` names whichever file is visible.** The same name can mean the library's file today and the user's tomorrow. Anything kept about a file under its name, such as a cache entry (section 4), has to record something of the file itself as well: its modification time and size, or its contents.
- **The name can be replaced.** A program that adds `state` itself with `Add_Name` replaces the run-time system's entry, as for any name already in the table.

### 4. `//cache` is the cache in the package state

- **`//cache` is the `cache` directory in the top layer of `//state`,** that is, in `home/package-state/<package>`. It is not an overlay: the library has no cache (section 2).
- **`Rose.Paths` creates it the first time a path that starts with `//cache` is resolved,** if there isn't one, as `Ada.Directories.Create_Directory` does (ADR 0056). That makes the entry at once, so it exists even if the program then fails.
- **The directory is created on first use, not at launch.** A command that declares `Files.Package_State` for its saves never gets a `cache` directory it doesn't use.
- **With no package state there is no cache.** Without the role, or with the role bound to the null directory, every path under `//cache` raises `Name_Error`, as for any name that isn't there. A program that copes with a missing cache (section 2) carries on without one.
- **`//cache` keeps the view of the role,** a `Writable_Directory`, so a program can create, replace and delete files there (ADR 0036).

### 5. A program uses them with plain Ada

A program that declares the roles uses `//state` and `//cache` with `Ada.Text_IO`, `Ada.Streams.Stream_IO` and `Ada.Directories`, and needs no Rose-specific code:

```ada
Ada.Text_IO.Open (Prelude, Ada.Text_IO.In_File, "//state/modules/Prelude.hs");
Ada.Directories.Create_Path ("//cache/images");
```

Leander finds its modules under `//state/modules`, with the user's own versions first (#1483). It writes its compiled images under `//cache` instead of beside their sources (#1486).

### 6. The command line

- **`--help` shows both roles,** `Package_State` and `Package_Library`, and what each is bound to, as ADR 0040, section 1, says for `Package_State`. It doesn't list `//state` or `//cache` separately: they are names for what the roles give.
- **The user can bind either role to another directory** (ADR 0040, section 3), and `//state` and `//cache` follow. A test can start from an empty package state, or from a library of its own.

## Consequences

- **A user can change what a package reads from the library,** for themselves only, by putting their own version in their package state. Removing it brings the library's back.
- **The package doesn't know which layer a file came from,** and doesn't need to. One path in `//state` finds the user's version or the library's.
- **Ported programs keep their caches and read their data files with portable code.** A program that takes a data directory or a cache directory as a setting or an option can be given `//state` or `//cache`.
- **The user can see which of a package's data is disposable,** and can get space back by deleting caches, with no risk to saves or settings.
- **A cache is ordinary files in the user's home.** It is charged to the user's bank (ADR 0014), checkpointed like any other file, and copied in a backup unless the backup leaves `cache` out.
- **The package is the boundary of its state, its cache and its library directory.** Every command of a package shares them, so the commands must agree on what they hold. A command of another package can't see them.
- **Two processes of a package can write the same entry at once.** Each file is committed whole when it is closed (ADR 0045, section 5), so a reader never sees half an entry. The last to commit wins.
- **A user's override can break the package,** for example a Prelude that doesn't define what Leander expects. That is the user's choice, it affects only that user, and deleting the override undoes it.
- **`state` and `cache` become names that the run-time system gives,** beside `.`. Petal's table has neither, so they don't shadow a name that petal gives.
- **One new role,** `Files.Package_Library`, which petal binds. There's no new interface, and nothing changes in the user server or auth.

## Alternatives considered

- **The command declares `Files.Named_Directories`** and `Rose.Paths` finds `library/<package>` there itself. That gives the command read access to every named directory, and keeps what it actually reads out of its IDL.
- **A union directory served by a process,** so that the overlay is a cap that petal hands over. It would work for programs that don't use `Rose.Paths`, but it puts a server and its IPC behind every lookup, for a merge that the run-time system can do in the program.
- **A Plan 9 union, merged only at the name.** The user's `modules` directory would hide all of the library's modules as soon as it held one file of its own.
- **Copying a library file into the top layer** when a program opens it to append, as overlayfs does. A program would change the user's data without saying so, and a later version of the library file would never be seen.
- **Whiteouts,** entries in the top layer that hide a library file without replacing it. Nothing needs them yet (see the open questions).
- **The program reads the two directories itself.** Every program with data files would write the same merge, differently.
- **A separate `Cache_Directory` role, outside `home`,** one directory per user per command (the first proposal in #1488). ADR 0040 rejected both parts for package state: a directory beside `home` hides the user's own data from them, and one directory per command stops a package's commands from sharing, and loses the data when a command is renamed. Neither reason is different for a cache.
- **A cache beside each source,** as Leander does on other systems. It fails in read-only directories such as `//library`, and it puts the program's files among the user's.
- **`//package-state` for the state directory,** to match its name in the home directory. `//state` is shorter, and within a program there is only one package's state to name.
- **Creating `cache` when the command starts.** It would create a directory for every command with package state, including those that only keep saves.

## Open questions

- **Hiding a library file.** A user can replace a library file but can't remove it from `//state`. If a package ever needs that, whiteouts would be the way, at the cost of entries that mean "not here".
- **Settings.** ADR 0042, section 7, layers a package's settings overrides over its installed defaults, leaf by leaf, in the `Rose.Configuration` library. If the defaults were in the package's library directory, the settings could be `//state/settings`, and the library would need no layering of its own.
- **Leaving `cache` out of listings and backups.** ADR 0040 asks whether a directory should be able to carry a "not listed by default" property. A cache is the clearest case for one, and for a "not backed up" property too.
- **Limits.** A cache can grow without bound. Should a package's cache be able to have a quota of its own, or should the run-time system empty it beyond some size?
- **Emptying caches on update.** When a package is updated, its old cache may no longer be usable. Section 2 makes the program responsible for noticing, but the updater could empty the cache, which would make that check a second line of defence.

## Implementation

1. The `Files.Package_Library` role. Petal binds it to `library/<package>`, or to the null directory, and shows it in `--help`.
2. `Rose.Paths.Use_Role` keeps `Files.Package_State` and `Files.Package_Library`, and names them `//state`.
3. `Rose.Paths` resolves names under `//state` across both layers (section 3), for lookups, listings, opening, creating, deleting and renaming, and `Rose.Paths.Directories` does the same for Ada.Directories.
4. `Rose.Paths` resolves `//cache` to `cache` in the top layer, creating it on first use, or raising `Name_Error` when there is no package state.
5. The host library (`--target host`) gives `//state` and `//cache` directories of its own, so that a program built for the host finds them too (#1101).
6. The installer puts a package's library files in `library/<package>`, and refuses a `cache` directory there.
7. A test command, with files of its own in the library, that:
   - reads a library file through `//state`;
   - overrides it in its package state and reads the override;
   - deletes the override and reads the library's file again;
   - checks that appending to a library-only file raises `Use_Error`;
   - writes an entry to `//cache` and reads it back on a later run;
   - carries on after the cache has been deleted;
   - checks that `//cache` raises `Name_Error` when `Package_State` is bound to the null directory.
8. The uninstaller removes `cache` even when it keeps the rest of the package state.
9. The Rose Book: `files.adoc` and `programs.adoc`, where they describe package state, the library and the table of names.
10. Leander finds its modules under `//state` (#1483) and its images under `//cache` (#1486).
