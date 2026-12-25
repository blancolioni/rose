# 62. Library roles: a library's installed files, for the commands that link it

- **Status:** Accepted
- **Date:** 2026-12-08
- **Amended by:** [ADR 0077](0077-installing-packages.md): a library role names the major of its package that the command was built against, and a package's library directory is `library/<package>-<major>` (sections 1 and 3)
- **Related:** #1520 (this decision), #1521 to #1525 and blancolioni/idle#169 (its implementation), [ADR 0021](0021-privilege.md) (categories), [ADR 0029](0029-installed-capabilities.md) (what a command can reach is in its IDL), [ADR 0034](0034-interface-packages.md) (interface groups), [ADR 0040](0040-package-state.md) (package state, the null directory), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0059](0059-scripted-layouts.md) (trellis's scripts, run by Raven), [ADR 0060](0060-package-caches.md) (`Package_Library` and `//state`)

## Context

Some libraries come with files that they read at run time. Raven, the Scheme interpreter, reads its R7RS libraries, such as `(scheme base)`, from source files. Leander, the Haskell compiler, reads its Prelude and other standard modules. Neither runs on its own: each is linked into a command, and some of those commands belong to other packages. Trellis runs its scripts with Raven (ADR 0059), and may use Leander later (#1505). The `scheme` command (#1037) is a REPL around Raven.

So the library has to find its files whichever command it is linked into, and that command's IDL has to show that it reads them (ADR 0029).

### What exists today

- **`Files.Package_Library` gives the command's own package's directory in the library,** `library/<package>` (ADR 0060, section 1). Petal binds it from the package that the command's launch manifest names. Trellis would get `library/<trellis's package>`, not Raven's files.
- **`Files.Named_Directories` gives every named directory at once,** `//library` among them. ADR 0060 rejected it for package files: it gives a command far more than it reads, and keeps what it actually reads out of its IDL.
- **Raven embeds `(scheme base)` in its Ada source** on Rose, so that it works with neither role. That doesn't scale: the embedded copy has to be kept in step with the installed one, every library would need its own embedding, and a large standard library makes every command that links it larger.
- **Leander's `Resource_Path` is `//library/leander/`,** which only a command with `Files.Named_Directories` can read. #1483 moves the `leander` command to `//state`, its own package state over its own library.
- **A role's member is named by the last part of its name** (ADR 0034): `Time.Clock_Service` is the member `Clock_Service`. A command can't have two members of the same name.
- **A role can carry an aspect.** `Category` marks a privileged grant that the rights broker gives (ADR 0021), and idle writes it into the command's metadata for the launcher.

## Decision

### 1. A library declares a library role

A library whose code reads installed files declares a role for them, with the `Library` aspect, which names the package whose library directory the role gives:

```
--  Raven's R7RS libraries, (scheme base) and the rest, as installed in
--  library/language-raven.

role Language.Raven_Library : Files.Directory
  with Library => "Language.Raven";
```

- **The aspect names the package,** and the launcher binds the role to that package's directory in the library, `library/<package>`, in the file naming convention of ADR 0040, section 2. The package is the one whose install puts the files there.
- **The package is named in the aspect, not taken from the role's name.** Each library role needs a member name of its own, so that a command can link two libraries: `Language.Raven_Library` and `Language.Leander_Library`, not two members both called `Library`.
- **The role's interface is `Files.Directory`.** The library is read-only all the way down (ADR 0050, section 3). Idle refuses a library role with any other interface.
- **A library role is public, with no category,** as `Package_Library` is. It gives only what every user can already read. Idle refuses a role with both `Library` and `Category`.
- **The role is declared with the library,** in `interfaces/` for a library that Rose builds, or in the library's own IDL for one that it doesn't.

### 2. A command that links the library declares the role

```
command Rose.Core.Trellis : ..., Language.Raven_Library
```

- **The role is in the command's IDL and in `--help`,** with what it's bound to, so what the command can read is visible (ADR 0029). There is no other way for a library to reach its files.
- **A library that needs another library's files** needs that library's role too, and the command declares both. Nothing expands one role into others for now.
- **A library's own command declares its library role too,** even when it is in the same package and also declares `Package_Library`. Both give the same directory. The library's code then has one way to find its files, whichever command it is in.

### 3. Launchers bind it to `library/<package>`

- **Idle writes the aspect into the command's metadata,** beside the role's `category`, as a line naming the member and the package.
- **Petal binds a library role** as it binds `Package_Library`, with the package from the aspect instead of the command's own: `library/<package>`, read-only, or the null directory when the package has nothing in the library or petal doesn't hold the library (ADR 0040, section 5). Never the null cap, so a command never has to check for one.
- **Petal knows nothing about any particular library.** A new library needs a role and an install, and no change to petal or idle.
- **A role with a major is an installed package's library** (amended by #2078). Idle's `Major` aspect adds the major to the line, and petal binds the role to the library that the packages server installed for that package and major (ADR 0077), `library/<package>-<major>`. If that major isn't installed, petal binds `library/<package>`, the base system's, as for a role without a major. A command's own `Package_Library` is bound the same way, with the major of its own version, when the packages server has its package.
- **Every launcher that binds a command's roles binds library roles,** not only petal. The surface console launches trellis (#655), so it needs the library too. A launcher that doesn't hold the library gives the null directory.

### 4. `Rose.Paths` names it `//library/<package>`

- **Idle's generated main gives the run-time system each library role with its package,** as it gives every role member by name (ADR 0045, section 6). `Rose.Paths` keeps it under the package's directory name.
- **`//library/<package>/...` starts from the role's directory,** when `<package>` is the directory name of a granted library role, with the read-only view.
- **Every other `//library/...` path goes on as it does now,** to `Files.Named_Directories` if the program has it. A program with both sees the same files either way, because both are the same directory of the same library.
- **Listing `//library`** gives the `Files.Named_Directories` entry if the program has one, and otherwise only the granted library packages.
- **A program that adds `library` itself with `Add_Name`** replaces all of this, as for any name in the table.
- **On the host target (`--target host`), `//library/<package>`** is a directory of the host build, as `//state` is (#1497), so that a library's code reads the same path on both targets.

So Raven opens `//library/language-raven/scheme/base.sld`. That is the file's name in petal's table too, and in any program that holds the whole library.

### 5. The host program can point the library elsewhere

- **The library's role gives it a default,** and the library's own setting can replace it: Raven's `Library_Path`, Leander's module path.
- **The `leander` command sets its path to `//state/`** (#1483), so that a user's own Prelude, in the leander package's state, is found before the library's. Trellis keeps the default.
- **Library roles have no overlay.** A user's override in one package's state changes what that package's commands see (ADR 0060), and nothing else. A user who changes the Prelude for the `leander` REPL doesn't change what trellis's layouts are compiled against. If a package that links a library wants its users to override that library's files, it can layer them itself, through its own `//state`.

### 6. No embedded copies

- **Raven stops embedding `(scheme base)` on Rose.** Its R7RS library sources are installed in `library/language-raven`, and found through the role.
- **A library whose role is bound to the null directory fails when it needs a file,** with an error that says the library isn't installed. A library doesn't keep a second, embedded copy to fall back on.

## Consequences

- **A library's installed files reach every command that links it,** in any package, through one name.
- **What a command reads is in its IDL.** `--help` shows which libraries' files a command reads, and where they are bound.
- **No library is special to petal, idle or the console.** A new library is a role, an install list entry and its files.
- **A library's files are installed once** and shared by every command that uses them, and an update of the library's package updates them for all of those commands at once.
- **A command that links a library but doesn't declare its role** gets the null directory's behaviour: `Name_Error` on the first file it opens. That shows up the first time the command runs, not as a silent difference.
- **Raven's Rose build gets smaller,** and the `scheme` command and trellis read the same `(scheme base)`.
- **Library code is portable between Rose and the host,** since both give `//library/<package>`.
- **A user can't override a library's files for a command outside the library's package.** That is deliberate (section 5), and it is listed as an open question.
- **Every launcher has a little more to do.** The console has to hold the library before it can launch trellis with Raven's role.

## Alternatives considered

- **`Files.Named_Directories`,** for every command that links a library. It gives every named directory, and hides which ones the command reads (ADR 0060 rejected it for the same reason).
- **The role's package taken from its name,** for example `Language.Raven.Library` for `Language.Raven`. Every library role's member would be called `Library`, and a command couldn't link two libraries.
- **A convention instead of an aspect,** such as binding any role whose name ends in `_Library`. A role's meaning would depend on its spelling, and a typo would give the null directory without any error. `Category` already sets the pattern of an aspect that the launcher reads.
- **A parameter on `Package_Library`,** such as `Files.Package_Library (Language.Raven)`. Roles have no parameters, and the aspect gives the same binding without adding them.
- **A role written for each library into petal,** with its own kind in `Rose.Command_Signatures`. Every new library would need a change to petal and every other launcher.
- **The command's install copies the library's files** into its own `library/<package>`. The files would be installed once for every command that links the library, and the copies would drift apart when the library is updated.
- **Embedding the files in the library's code,** as Raven does today. The embedded copy and the installed one drift apart, and the command grows by the size of the library's files.
- **An overlay of the library's package state over a library role,** as `//state` does for the command's own package. A user's change for one command would change another package's command without its knowing.

## Open questions

- **Overriding a library's files for another package's commands.** If users want their own Prelude in trellis's layouts, trellis can put its own `//state/modules` ahead of the library in Leander's path. Whether that should be a general mechanism is left until a second case appears.
- **Libraries that depend on libraries.** For now a command declares each library's role. If chains grow, a library role could name the roles it needs, and idle could add them.
- **Versions.** All the commands that link a library read the same installed files. A command built against an older version of a library could find newer files there. Nothing records which version of a library a command was built with.

## Implementation

1. Idle (blancolioni/idle#169): the `Library` aspect on roles, its checks, the metadata line, and the generated call that gives the run-time system the role and its package. This goes before the Rose side, which needs it.
2. `Rose.Command_Signatures`, petal and `--help` bind library roles (#1521).
3. `Rose.Paths` names them `//library/<package>`, on Rose and on the host (#1522).
4. Every launcher that binds roles binds library roles: the console, so that trellis can be given Raven's role (#1523).
5. Raven: `Language.Raven_Library`, the install of its Scheme library in `library/language-raven`, its Rose paths body, and no embedded `(scheme base)` (#1524).
6. Leander: `Language.Leander_Library`, and a module path that the host program can set, defaulting to the library role (#1525).
7. The Rose Book, `files.adoc` and `programs.adoc`, where they describe the library and the roles that reach it.
