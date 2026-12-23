# 50. The library directory: content that comes with Rose

- **Status:** Accepted
- **Date:** 2026-12-01
- **Amended by:** [ADR 0077](0077-installing-packages.md): the `packages` server holds the right to link into `library` after the install, so packages can be added, updated and removed (section 6); and by [ADR 0078](0078-usb-sticks-in-media.md): `media` is a second named directory that the system provides as an entry of `system`, for USB sticks (section 4)
- **Related:** #1289 (this decision), #1039 (the Z-code interpreter, whose story is the first file in the library), [ADR 0003](0003-directories-files-and-users.md) (directories, files and users), [ADR 0031](0031-updating-an-installation.md) (updating an installation), [ADR 0035](0035-system-directory-and-special-files.md) (the system directory, whose open question on more named directories this answers), [ADR 0036](0036-directory-views.md) (directory views, linking and read-only entries, sections 3, 7 and 8), [ADR 0044](0044-petal-paths-as-uri-references.md) (petal's table of named directories), #1100 (the install list), #1293 (publishing to other users)

## Context

Rose is starting to come with content that isn't a program: the story file for the Z-code interpreter (#1039), and later the roguelike's data (#1040) and Scheme's library (raven#208). Every user should be able to read it, and none should be able to change it.

Neither of the directories that petal names today is the place for it:

- **`//home` is the user's.** A copy in each home would be changed or deleted by its owner, and an install with a second user would need a second copy.
- **`//system` holds services and facts about the running system** (ADR 0035): `null`, `version` and `views`. A story isn't one.

Two facts about the code shape the decision:

- **Petal's caps arrive by position.** Petal gets `system` as a role, from the supervisor, or from the console on a surface through terminal and session. The supervisor and the console are persistent, and an update doesn't replace them (ADR 0031), so they keep sending petal the caps they send today. A new role for petal would move its `User` argument, which is why petal still declares its retired `Delete_Cap` role.
- **Only whoever launches a directory can protect its files.** `Make_Read_Only` is a right of the directory command's `Linking` result (ADR 0036, section 8). A directory made with `Create_Directory` drops its own, so its files can't be made read-only by anyone.

## Decision

### 1. A `library` directory, created at install

- **The installer creates a directory process for `library`,** as it does for `system` (ADR 0035, section 1), and saves it like any other process.
- **It is the same for every user.**

### 2. Only the installer writes it

- **The install list says what goes in it** (#1100). A line in the category `library`, with the action `copy`, names a file by its path below `/rose/install/library` on the install media, such as `stories/zork1.z3`. The installer copies it to the same path in `library`.
- **Each directory on a path is a directory process that the installer launches,** and links into the one above it (ADR 0036, section 7), so that the installer holds the right to protect the files of every directory in the library.
- **Each file is made read-only** once it is written (ADR 0036, section 8).
- **The installer keeps no cap to `library`** after the install, apart from the entry in `system` (section 3).

### 3. It is an entry of `system`

- **The installer links `library` into `system` as `library`,** as it links in `null-directory` (#1045).
- **Whoever holds `system` reaches it, read-only all the way down.** `system` is given out as a `Fixed_Directory`, so `library` and its directories come back as `Fixed_Directory` too (ADR 0036, section 3), and its files are read-only (section 2). Nobody can add to the library, rename in it or delete from it, or change a file.
- **No role changes.** Petal, the supervisor, the console, terminal and session keep the roles they have, and the caps go on arriving where petal expects them.

### 4. Petal names it `//library`

- **Petal adds `library` to its table of named directories** (ADR 0044) when it is given `system`, if `system` has a directory called `library`. It is read-only, as `system` is.
- **`//library/stories/zork1.z3` and `//system/library/stories/zork1.z3` are the same file.** `//library` is the name the book and the commands use.
- **This answers ADR 0035's open question on more named directories:** the system provides a named directory as an entry of `system` that petal knows by name. `library` is the only one so far.

### 5. Users keep their own content in `//home`

- **The library is for what comes with Rose.** A user's own stories are in their home.
- **Publishing to other users is left open** (#1293), either as a fourth named directory or as a command that adds to `library`.

### 6. Updates

- **An update can't add to `library` yet.** Nothing holds the right to link into `system` or to write `library` after the install (ADR 0035's open question on who holds the writable `system`), so a system installed before this has no `//library` after an update, and petal leaves it out of its table. A new library file reaches an installed system only once that question is answered.

### 7. Implementation

1. The install list's category `library` and action `copy`, which `scripts/check-install-list` and restore's parser accept. A library line's name may have `/` in it, and no other line's may.
2. The build copies each file that the Makefile's `LIBRARY` names to `build/install/library`, and so to `/rose/install/library` on the ISO.
3. Restore sends init each library file as it sends a program, with its reader, its size and the action `copy`, and the path as the name.
4. Init launches `library` and the directories below it, copies each file and makes it read-only, and links `library` into `system`.
5. Petal adds `//library` (section 4).
6. The first file: `stories/zork1.z3` (#1039), with its licence.
7. A boot test that lists `//library/stories`, and that writing to its story is refused.

## Consequences

- **Content that comes with Rose has a place,** and every user sees the same copy.
- **Nothing about the session's caps changes,** so a system updated from 0.4 keeps working, without a library.
- **There are two paths to each library file.** Both are read-only.
- **A library is limited to the directories that init launches during the install,** each a process.
- **The install list is no longer only programs.**

## Alternatives considered

- **A `Library_Directory` role** through the supervisor, the console, terminal, session and petal. It gives `//library` without a second path, but changes five programs, and the persistent supervisor and console of an updated system would send petal its caps in the wrong places.
- **Directories made with `Create_Directory`** below `library`. Simpler, but their files couldn't be made read-only, so every user could change them.
- **A copy in each home.** Each user could change or delete it, and a new user would get none.
- **Only `//system/library`,** with no name in petal's table. It works, but the library isn't a fact about the running system, and `//library` is what a user should type.

## Open questions

- **Who holds the right to write `library`, so that an update can add to it?** This is ADR 0035's open question on the writable `system`, followed up in #1302.
- **Publishing** (#1293).

## Follow-up work

- #1289: the implementation, in the order of section 7.
- #1288: `aragain` opens stories in `//library/stories`.
- #1302: updating the library.
