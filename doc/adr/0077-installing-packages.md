# 77. Installing packages: florist, and a package for each program outside the base system

- **Status:** Accepted
- **Date:** 2026-12-23
- **Amended by:** #2390: the packages server keeps the sequence numbers of the system's sources, and florist those of a user's own (section 7); #2295: the display is one package, `Display.Trellis`, and a package can provide what the base system looks for, at points that the base defines (sections 8 and 11); #2420-#2423: a package's summary and keywords, in its manifest and in the index, the sources' readable pages, and `florist search` (sections 1 and 7); #2083: the console supervisor, not login, asks `packages` for a user's layer, through `Packages.User_Layers`, which only it holds, and gives the session the layer and the layer's lookup, and `packages` makes `home/packages` (sections 2 and 3); plain `florist` works on the user's layer, sees the system's through `Packages.Installed_Service`, and marks a package whose archive was deleted, with `Packages.Maintenance.Archive_Deleted` (sections 3, 4 and 5); #2086: the server keeps a major's previous archive until its next update or removal, `florist install` updates an installed major, going back only to a version that is named, a hold keeps only the installed version, and a user's `florist` says when a need of the user's packages isn't met (sections 6 and 9); #2088: the update boot offers each package on the media to the system's layer, which updates only a package that it has, and the update boot can't see a withdrawn version (sections 8 and 10); #2341: a package's name doesn't count case, two names that give one archive name can't both be installed or in one index, and a full name wins over another's last part (section 9)
- **Related:** #655 (the console launches trellis), #1498 (the uninstaller), #1941 (text-only installs), #1853 (TLS), #1860 (ECDSA verification), #2076 (installing into a user's bank), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed commands and the registry), [ADR 0014](0014-banks.md) (banks), [ADR 0021](0021-privilege.md) (privilege and `sudo`), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), [ADR 0031](0031-updating-an-installation.md) (updating an installation), [ADR 0035](0035-system-directory-and-special-files.md) (the system directory), [ADR 0040](0040-package-state.md) (package state), [ADR 0042](0042-configuration-as-a-tree.md) (configuration), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0057](0057-urls-name-things-to-read.md) (URLs), [ADR 0060](0060-package-caches.md) (package caches), [ADR 0062](0062-library-roles.md) (library roles), [ADR 0065](0065-trellis-scripts-in-haskell.md) (trellis scripts in Haskell), [ADR 0069](0069-the-x86-64-target.md) (the x86_64 target), [ADR 0071](0071-tls-1-3.md) (TLS 1.3), [ADR 0074](0074-zip-archives-as-a-file-kind.md) (zip archives), [ADR 0076](0076-what-leaves-the-core-repository.md) (what leaves the core repository)

## Context

Everything on a Rose system arrives on the install media. The install list (`src/servers/restore/install.list`) names each program and each library file, init installs them on the install boot, and the update boot installs them again (ADR 0031). Nothing can be added to a running system afterwards, and nothing is removed.

That has two costs.

- **Adding a program edits the core.** Leander is a submodule pinned to a commit. Its command is a line in the install list, and its library is 22 more lines, each a file that the Makefile copies from the submodule. A new Leander release is a core PR. ADR 0076 found the same for every program added since September, and made "installs without editing the core" a criterion for leaving the repository (section 4, criterion 4), with its own ADR to follow (step 3). This is that ADR.
- **A user can't install anything.** There is no way to get a program onto a running system, not even into one's own home, without rebuilding the install media.

### What exists today

- **Exec installs a program from a stream** and returns its launch cap: `Processes.Exec.Install (Executable, Name, Install_Caps)`. `Exec.Update` installs a new version under the same name and retires the old one, whose processes keep running it (ADR 0031, section 4).
- **The command registry maps names to launch caps.** `Commands.Map` adds and removes entries. Petal holds `Commands.Lookup` alone, through the `Commands.Find_Command` role, and finds each command by name.
- **Only init and the update boot hold `Exec` and `Commands.Map`.** Init gives them up when the install is done. ADR 0031 gives `restore-install` a way to reach them again on the update boot, and nothing else has one.
- **The library is written only at install.** Each directory is a directory process that the installer launches, each file is made read-only, and the installer keeps no cap to it afterwards (ADR 0050, section 2). An update can't add to it (ADR 0050, section 6), because nothing holds the writable `system` (ADR 0035's open question).
- **The registry already knows packages.** An IDL `package` declaration gives a name, a version, a licence and authors, which the IDL compiler copies into each command's metadata. Petal treats packages like Ada `use` clauses, so a command can be run by its qualified name (ADR 0002, section 3).
- **A package has places to keep things:** its directory in the library (`library/<package>`, ADR 0050 and ADR 0062), each user's state for it (`home/package-state/<package>`, ADR 0040), and its cache (ADR 0060).
- **A zip archive is a directory.** The zip command serves its tree, complete and read-only (ADR 0074).
- **`http://` URLs can be read** (ADR 0057). `https://` waits for TLS (ADR 0071, #1853), and ECDSA verification is one of its primitives (#1860).
- **Leander's library is used by the display.** Trellis's layouts are Haskell scripts (ADR 0065), compiled against `Trellis.hs` and `Trellis/Host.hs`, which are installed in Leander's library directory, `library/language-leander`, beside the Prelude.
- **Trellis is a command, wired at install.** The install list saves it as a command with the flag `provides_display_server`, and the installer gives its launch cap to the console on the surface, which launches it (#655). A text-only install leaves it out, and the update boot tells a text-only system by trellis's absence from the registry (#1941).

### What is particular to Rose

On Unix, installing needs root because programs go into shared directories that every user's search path reads, and a program runs with all of its user's authority. Neither is true on Rose. A program can reach only what it is given. Installing it gives it nothing: its signature lists every cap it can be given (ADR 0002), and its installed caps can only be lookup-only (ADR 0029, section 4). Installing a program for oneself therefore puts no one else at risk, and needs no privilege. Only changing what every user sees does.

## Decision

### 1. A package is a signed zip archive

A package is one file, a zip archive (ADR 0074), with this tree:

```
manifest              what the package is and what it installs
bin/<command>         each command's executable
bin/<command>.caps    its caps file, if it asks for caps (#2117)
library/...           the package's files, which become its major's library directory (section 9)
signature             a signature of the manifest
```

- **The manifest** is a text file of records (ADR 0047). It gives the package's name, as in its IDL `package` declaration (`Language.Leander`); what the package is, as a summary and keywords (amended by #2420); its version (section 9); its state version (section 9); the Rose series that it was built for, the interface level of that series it needs, and the target (`i686` or `x86_64`, ADR 0069); each command, with its executable's path and the SHA-256 of the executable; the SHA-256 of each library file; and the packages that it needs, each with its major and the lowest version that it needs (section 9).
- **The signature signs the manifest,** and the manifest gives the hash of every other entry, so one signature covers the whole package. It is ECDSA P-256 with SHA-256, so it uses the verifier that TLS needs anyway (#1860) and nothing more.
- **The manifest is text, one entry to a line** (amended by #2071). The record files of ADR 0047 hold one record type each, and a manifest has four kinds of entry, so its records are lines of text, which `cat` shows as they are signed. The format is in the next subsection.
- **The archive is kept, not unpacked.** The package's library directory is the archive's `library` tree, which the zip command serves read-only (ADR 0074, section 3). An update is a new archive, and an uninstall deletes one file. A packager stores files that are read often, such as Leander's `.skix` images, rather than deflating them.
- **What a package can contain, for now:** commands and library files. A persistent process, a server that is started at install, a driver, or an interface of the package's own is not something that a package can install yet (section 12). A command that a persistent process of the base system launches, as the console launches trellis, is still a command (section 8), and a package says that it provides one with a `provides` line (section 11; amended by #2295).
- **A program's default settings are files in its package's library** (amended by #2246). A program whose settings the system or a user can override, as trellis's are (ADR 0051), ships its defaults in its own package, not as files of the base library, so a package installed after the install, with `florist`, has its defaults. What the program is given is the system's settings over its package's defaults, leaf by leaf, as ADR 0051, section 4 gives `//library/display`'s defaults today.

#### The manifest and the signature (#2071)

The manifest is UTF-8, each line ended by a line feed, with its fields separated by one space and no line empty. The first seven lines are always these, in this order:

```
format 1
package Language.Leander
version 0.1.0
state 0
series 0.6
level 553
target i686
```

Two kinds of line describe the package, after the header and before the entries (amended by #2420):

```
summary A Z-machine interpreter for interactive fiction
keyword game
keyword interactive-fiction
keyword z-machine
```

- **The summary** is one line that says what the package is, printable ASCII, at most 100 characters, not starting or ending with a space. It is the package declaration's `Summary` aspect, which idle already takes.
- **Each keyword** is a word of lower-case letters and digits, in parts joined by single dashes, at most 32 characters, with a line of its own, sorted, each once, at most 16. They are the package declaration's `Keywords` aspect, `Keywords => "game, interactive-fiction, z-machine"` (blancolioni/idle#193).
- **Both are required.** `make-package` refuses a package with no summary or no keyword, since a package that can't be found by what it is can only be found by someone who already knows its name. A release may change either (section 9): they describe the package, and installing it doesn't read them.
- **The format stays 1.** No released system reads a manifest before 0.6.0, the first series with packages, so the lines are added before any manifest is read by a release.

`format` is the manifest's own format, which is 1. `version` is MAJOR.MINOR.PATCH, with `-rcN` for a release candidate or `-dev` for a build that isn't a release (section 9). `state` is the state version, `series` and `level` the Rose series and its interface level (ADR 0031, section 2), and `target` is `i686` or `x86_64`. The entries follow, the commands first, then the files, then what the package needs, each kind sorted, so that one package has exactly one manifest:

```
command <name> <SHA-256 of bin/<name>> [<SHA-256 of bin/<name>.caps>]
file library/<path> <SHA-256>
needs <package> <major> <lowest version>
provides <point> <command>
```

- **Hashes** are SHA-256, as 64 lower-case hexadecimal digits.
- **A command** is a lower-case name with dashes, and its executable and caps file are always `bin/<name>` and `bin/<name>.caps`. Most commands ask for no caps, and a command with no caps file has none in the package, and no caps hash on its line (#2117).
- **A file's path** is below `library/`, in parts of letters, digits and `._+-`, none of them `.` or `..`.
- **A dependency** gives a major (`1`, or `0.4` below 1.0.0) and the lowest version that the package needs, which must be in that major. A package doesn't need itself.
- **Nothing else is in the archive.** Every entry but `manifest` and `signature` has its line, and every line has its entry.
- **A point** is one that the base system defines (section 11), such as `display`, and the command is one of the package's own, whose signature serves the point's interface. A package provides each point at most once. The `format` stays 1: no system reads a package with a `provides` line before this amendment (#2295).
- **A package has a command or a file,** or there is nothing to install.

The `signature` entry is 96 bytes: the key id, which is the SHA-256 of the signing key's public point as 64 bytes (x then y), then r and s of the ECDSA signature, 32 bytes each, big-endian. The key id says which trusted key to verify with, and r and s need no ASN.1 to read.

A key is a test key, a release key or a nightly key (amended by #2387). A build that isn't a release signs with a test key, which the build makes the first time it needs one, in `build/package-keys`. A release key is kept off the build machines and out of the tree, and doesn't sign a `-dev` version, nightly or not. A nightly key signs only nightly versions, `-dev.YYYYMMDD` (sections 7 and 9). The host tools are `scripts/make-package-key`, `scripts/make-package` and `scripts/check-package`. `make-package` signs deterministically (RFC 6979), stores the manifest and the signature, and writes the same archive for the same files, manifest and key.

### 2. A persistent `packages` server holds the right to install

A new persistent process, `packages`, holds what installing needs, and nothing else holds it after the install:

- `Processes.Exec`, to install and retire programs;
- the right to link entries into `library`, and to make and remove the directories of the groups that hold them (section 9), which answers ADR 0035's open question for `library` (and not for the rest of `system`);
- a writable directory of its own, `system/packages`, where it keeps the archives of the packages installed for everyone. Every user can read it through `//system/packages`, so anyone can see what is installed.

It serves two kinds of object:

- **The system's packages** (`Packages.System_Packages_Service`): install, update and remove a package for every user. This is a categorised role, `Category => "packages"`, so it is reached only through the rights broker and `sudo` (ADR 0021). Like every privileged role, it is served by the broker as a proxy, which is revoked when the command ends.
- **A user's packages** (`Packages.User_Packages`): install, update and remove a package for one user. Each user has one, created by `packages` the first time it is asked for, and the same afterwards. It is a public role, since all it can change is what that user sees.

**Only the console supervisor can ask for a user's layer** (amended by #2083). `packages` serves a third object, `Packages.User_Layers`, whose `For_User` gives the layer of the user whose `Users.User` it is given. Holding a user's `User` is being that user (ADR 0003), so it needs no other check. Init gives `User_Layers` to the supervisor and to no one else. Login doesn't launch petal, and doesn't need it: the supervisor launches the session, and asks for the layer when login gives it the user.

Both roles are `Packages.Maintenance`, which adds installing and removing to `Packages.Installed` (#2074). `Packages.Installed` is the reading side of a layer: it lists the layer's packages, gives a major's library directory, and inherits `Commands.Lookup`. A program that only looks, such as the console finding the display server (sections 8 and 11), can be given `Packages.Installed` alone, and can't change the layer. Each user's object looks a name up in three places, in this order:

1. the base system's registry, which init and the update boot fill, as now;
2. the system's packages;
3. the user's own packages.

**The supervisor gives the session the user's layer, and its lookup** (amended by #2083; it was login, giving the layer itself):

- the layer, a `Packages.Maintenance`, for the `Packages.User_Packages` role, which `florist` takes;
- its `Commands.Lookup` view, for `Commands.Find_Command`, in place of the system's.

The view comes from the layer as a generated client's conversion gets it (#2206), and its holder can't get the layer back from it, so a command that only looks up commands can't install. Petal finds commands through that one cap, as before, knowing nothing about packages. `Packages.Installed_Service` stays the system's layer, as its role says, so that a page of the system's packages, such as serve's, shows the system's. Petal binds library roles from the layer's own `Packages.Installed` view, which it gets from the layer as above, in place of the system's: the layer answers from the user's packages, then the system's (section 3). The console's windows get the layer and the lookup from the supervisor, with the rest of the session's caps (`Screens.Session_Console`'s `Set_Session` and `Set_User_Packages`), and pass them to `window-terminal`, `session` and their petal. Without `User_Layers`, or if `packages` can't make the layer, the session gets the system's lookup, and no `Packages.User_Packages`.

**A command name is never taken over by a later layer.** A user's package can't hide a system command, and a system package can't hide a base one, since a user typing `date` under `sudo` must get the `date` that they think they are getting. A command whose name is already visible from an earlier layer is installed, with the warning that ADR 0002 already gives, and is run by its qualified name, such as `language.leander.leander`. **The one exception is the same package and major, from the same publisher:** a user who installs their own copy of a major that the system has, signed by the key that signed the system's copy, gets their own copy's commands, newer or older, because it is the same package and the user chose the version (section 10).

**Exec's names come from `packages`.** Exec names each installed program, and two users can have two versions of one package installed, and one layer can have two majors (section 9). `packages` gives exec a name that includes the layer, the package, the major and the version, so that exec's names never collide.

### 3. Installing for oneself needs no privilege

`florist install leander` installs Leander for the user who runs it.

- **It is charged to the user.** Each user's object holds a sub-bank of the user's bank, which the user server gives it (ADR 0014), and exec reserves the user's executables from it, so a user's packages use the user's storage, and a limit on the user's bank limits them too.
- **The archive is kept in the user's home,** in `home/packages`, which `packages` makes, through the home that the user's `User` gives it, on the user's first install (amended by #2083). An entry of that name that `packages` didn't make is left alone, and the install is refused. The user can see the archive, back it up and delete it. Deleting it by hand removes the package's library files. `florist list` notices this, asking the layer with `Archive_Deleted`, since `florist` holds no cap to the home, and marks the package with the `florist remove` that removes it (amended by #2083). Listing doesn't remove anything, so `florist list` doesn't ask.
- **The package's library is the user's.** Petal binds a library role (ADR 0062) and `Package_Library` for a user's package to that archive's `library` tree. It asks the user's `Packages.User_Packages` for the package's library directory, and that object answers from the user's packages, then from the system's library.
- **It gives the package nothing.** The package's commands get what their signatures say, bound as for any command. A categorised role is asked of the rights broker, which decides by the user's policy and doesn't trust the command's metadata (ADR 0021, section 3). So a package that a user installs can do no more than its user could do by running the same code.
- **Nothing that the user installs is seen by anyone else.** Another user's lookup never reaches it.

#### The user's packages bank, and the programs in it (#2076)

Exec reserves the pages of a user's executables from the user's packages bank. Destroying a bank releases everything reserved from it, even what a process still maps (ADR 0014, section 3), so the bank must not go while its programs can still run. Settled by #2076:

- **Only the user's object holds the bank,** and it never destroys it. Removing a package retires its programs (section 6), and exec frees each one's pages once no process runs it (#875), which gives them back to the bank. The bank itself stays as long as the user does.
- **So the bank goes only with the user's bank,** when the user is deleted or the whole tree above it is destroyed. That destroys the user's sessions as well (ADR 0014, section 2), and with them every process that the user started against a bank of their own, which is every process that could have been running one of these programs: no one else can find them (above).
- **Exec registers each program in a user's bank as a dependent of that bank** (ADR 0014, section 3, as amended by #448). When the bank is destroyed, exec retires the program and forgets its pages, which the store has already released. Its launch caps fail from then on, as a program retired with no new version does (#2075). After a restore, exec registers them again, as it does its processes, and retires any whose bank has gone.
- **One process can outlive the bank:** one that the user ran against a bank outside their own, whose cap they were given (ADR 0021, section 3). It loses its code and faults the next time it runs a page of it. That is the rule that ADR 0014 already gives for shared storage (its section 5) on a bank that someone else can destroy: a process mustn't depend on the lifetime of a bank that it doesn't control. Petal doesn't refuse such a launch, since the user chose both the program and the bank.

### 4. Installing for everyone needs `Package_Admin`

`sudo packages florist install leander` installs Leander for every user.

- **`florist` takes `Packages.System_Packages_Service` as an optional role** (ADR 0021, section 1). Plain `florist` gets the null cap for it and works on the user's own packages, the layer that the session gives it as `Packages.User_Packages`, and sees the system's through `Packages.Installed_Service` (amended by #2083): a major that the system has is installed for the user too, and isn't installed again, and what a user's package needs may be the system's. `florist list` lists the user's packages and then the system's, marked as whose they are, and `florist remove` removes only the user's. Under `sudo packages`, it gets the system's packages and works on those.
- **The archive goes in `system/packages`,** and `packages` links its `library` tree into `library` as the major's library directory, `library/language/leander/1` (section 9), so it is in `//library` for every user.
- **It is charged to `packages`'s own bank,** which init creates under the root bank with a limit set at install.

### 5. Installing checks before it changes anything

`packages` does the checking itself, because `florist` runs as the user and isn't trusted with the system's packages.

1. **Verify.** The signature must be made by a key that the layer trusts (section 7), and every entry's hash must match the manifest. An unsigned package, or one signed by a key that isn't trusted, is refused for the system. For the user's own packages it is a question, which `florist` asks, and the answer is recorded with the package.
2. **Check the series.** Within a series, interfaces only grow (ADR 0031, section 2), so a package built for 0.6.0 runs on any 0.6.N where N is at least the release whose interface level the manifest gives. A package built for another series is refused.
3. **Check what it needs.** Each package in its manifest must be installed, in the major that it names and at least the lowest version, in the same layer or an earlier one. `florist` offers to install what is missing, before the package, with the newest version of that major (section 9). A version that the sources don't have is refused (section 10).
4. **Show the signatures.** `florist` lists each command with the roles and arguments in its signature, and the categories of any categorised roles, before installing: a command's signature is what it can reach (ADR 0002). Installed arguments (ADR 0029) are shown with what they will be bound to, and each point that the package provides is shown with what it changes, in the base system's words (section 11). The user confirms, as every install asks first.
5. **Install the executables** with `Exec.Install`, and resolve each installed argument from the package's own tree or another package's exports (ADR 0029, section 5). Nothing can find them yet.
6. **Make it visible in one step.** `packages` adds the package's record to the layer's table, which is when lookups first find its commands and its library. For the system, it then links the major's library directory (section 9). `Install` takes one archive, so when an install brings its dependencies with it, `florist` installs them first, each in its own step (amended by #2074). A restore between two of them leaves the dependencies installed, and each is a package in its own right; an install of them all in one step would need `packages` to keep a list of archives for its caller between calls.

**The first `florist` (amended by #2082).** `florist install --archive PATH` installs an archive that the user has, rather than `florist install PATH`: petal binds positional words in the order that they are declared, so a positional archive and the positional name that `florist install leander` takes from a source (#2085) can't both be first. `florist` reads the manifest and each command's signature from the archive itself, from the `.rose_command` section of the command's executable, with the reader that `exec` uses (`Rose.Find_Elf_Section`). The confirmation is `Install it? [y/N]`, and `--yes` or `-y` skips it. Without `sudo packages`, it installs for the user who runs it (#2083).

A restore in the middle of an install comes back to a `packages` whose table either has the package or doesn't. The executables of an install that never finished are retired on `Restored`.

### 6. Updating and removing

- **`florist update leander`** asks the package's source for the newest version of each installed major (section 9). If it is newer than the installed version, it installs it as in section 5 with `Exec.Update`, so the old version is retired and its running processes finish with the old code (ADR 0031, section 4). The table then names the new archive, and the old archive is kept until the major's next update or removal (amended by #2086): petal binds a library role to the archive's tree, which ends with the archive, so a process that the old version started keeps its library until the next change, and a restore during the update finds the archive that the table names.
- **`florist install` updates an installed major** (amended by #2086). A package to install that needs a later version of a major than the one installed updates it, as `florist update` would, and is refused if the major is held (section 10). A version that is named, `florist install leander@1.4.0`, replaces the installed version of its major, even a newer one, and `florist` warns that an older version refuses the state that a newer one has converted (section 9). Only a version that is named goes back: `florist update` never does, but for a withdrawn version (section 9). Checking the state before going back is #2477.
- **A new major is never an update.** `florist update` says that one exists, and `florist install leander@2` installs it beside the old major, which stays until it is removed (section 10). The short name `leander` moves to the new major.
- **`florist update`,** with no name, does the same for each package in the layer. An update within a major can't break a dependent (section 9), so it needs no check of what depends on it. It skips a major that is held, and replaces a withdrawn version (section 9).
- **A package's state is kept across updates.** The major's state directory, `home/package-state/language/leander/1`, belongs to the major, not to a version (ADR 0040, amended in section 9). Its format has a state version of its own (section 9).
- **`florist remove leander`** removes the package's record from the table, retires its executables, unlinks its library directory, and deletes its archive. With two majors installed, it names one: `florist remove leander@1`. It is refused while a package that needs that major is installed in the same layer, and `florist` names what needs it, which it reads with `Packages.Installed.Need_At`, each need of each installed package in turn (amended by #2082). `florist remove leander` names a package by the last part of its name, in any case, and a short name that two installed packages share is refused. A package in a later layer, another user's, doesn't stop it (section 10).
- **Removing a package for everyone leaves each user's state.** `packages` holds no cap to anyone's home, so it couldn't remove it if it tried. ADR 0040, section 7, is amended: each user removes their own state, with `florist forget leander@1`, which deletes `home/package-state/language/leander/1`, and the directories above it that are left empty. That is a step that the user takes, and not one that an administrator can take for them.

### 7. Sources

A *source* is a place that packages come from: an `http` URL, an index for each series and target below it, the archives beside each index (ADR 0057), and the key that signs them. A source has a name, such as `rose`, which `florist` shows and which `rose:leander` names.

- **A source has an index for each series and target** (amended by #2087), at `<url>/<series>/<target>/index`, with the archives beside it: `http://rose-os.org/packages/0.7/x86_64/index`. A system reads only the index for its own series and target, which stays as small as that one series and target's releases, although nothing is ever taken out of it (section 9).
- **The index is a text file, one entry to a line,** like the manifest (section 1). A header gives the index's format, the source's name, the series, the target, the index's *sequence number* and the time at which it was published. Then comes one line for each version of each package: its name, its version, the archive's path below the index, the archive's SHA-256, and whether the version is withdrawn, with a reason and the version that replaces it (section 9). Its exact syntax is below (#2388).
- **The index is signed** by the source's key, in `index.signature` beside it, which is 96 bytes in the form of a package's `signature` (section 1), over the index's bytes.
- **An old index is refused** (amended by #2087). A signature shows that the source's key signed an index, not that it is the newest one, and over `http` anyone between the source and the system can hand back an older index that is still signed. An older index would hide a withdrawn version (section 9) and every release since. So each index that a source publishes has a sequence number one higher than the last. A reader records the highest sequence number that it has read for each source, series and target, refuses an index with a lower one, and refuses one with the same number and other bytes, which only a misused key can make. **The packages server keeps the records of the system's sources** (amended by #2390): `florist` hands it each index of one of them that it reads (`Packages.Installed.Check_Index`), so one record serves every user, and none is handed an index older than one that anyone on the system has read. The server records only an index whose signature is by one of that source's keys, as the system's settings give them, so no one can raise the record to a number that the source never published. `florist` keeps the records of a user's own sources in its state (ADR 0040), since only that user reads them.
- **An index's age is shown, and can be limited.** `florist` says when the index that it read was published, so an index that has stopped changing is seen. A source's entry can give a longest age, and `florist` then refuses an index older than that, when the clock is trusted (`Realtime_Is_Trusted`), and says that it can't check the age when the clock isn't. `rose` gives no longest age, since its index changes only at a release, and `rose-nightly` gives seven days (below).
- **The keys are data.** A source's key is part of the source's entry, and the system's sources are installed configuration of the florist package (ADR 0042, section 5): its defaults hold the Rose project's source, `rose`, which serves the packages built from Rose's own releases. florist is a base command of `Rose.Core`, so they are in `//library/rose-core/florist/settings/sources`, which the build writes (#2389), and a user's own are in `settings/florist/sources` in the package state, after the system's, which they can't hide. A user adds sources for their own packages in their settings (ADR 0042, section 7). The system's sources are changed under `sudo packages` (#2391; until then, the build fixes them).
- **Signatures, not the transport, make a download safe.** Every archive is checked against its signed index and its own signature, so `http` is enough, and `florist` doesn't wait for TLS. When TLS is done, `https` sources work too, without any change here.
- **`florist install leander`** searches each source in order and installs the newest version of the newest major for the running series and target. `florist install leander@1` names a major. `florist install rose:leander` names the source. `florist install //home/leander-1.5.0.zip` installs a file that the user already has.
- **`florist search WORD...`** finds packages by what they are (amended by #2423). It reads each source's index for the running series and target, checked as `florist install` checks it, and shows each package that every word matches: a word matches one of the package's keywords exactly, or a part of its name or its summary, ignoring case. Each package is one line, with its name, its newest version that isn't withdrawn, the source's name when there is more than one source, its summary, and whether a major of it is installed. A source that can't be read is named and the others are still searched. With no word, it lists every package. Searching needs only the index, never an archive, which is why the index carries each package's summary and keywords (below).
- **Downloads go in `florist`'s cache** (ADR 0060), and are handed to `packages` as a `Files.File`.

**The index's syntax** (#2388). The index is ASCII, each line ended by a line feed, its fields separated by one space, and no line empty. Six lines of header come first, in this order, and then one line for each version of each package:

```
format 1
source rose
series 0.7
target x86_64
sequence 12
published 2027-01-03T00:30:00Z
package Language.Leander 1.5.0 language-leander-1.5.0.zip <SHA-256> withdrawn 1.5.1 breaks Prelude.skix
package Language.Leander 1.5.1 language-leander-1.5.1.zip <SHA-256>
package Language.Leander 1.10.0 language-leander-1.10.0.zip <SHA-256> withdrawn - no fix yet
about Language.Leander A lazy functional language, close to Haskell
keywords Language.Leander functional haskell language
```

- **The header** gives the format, the source's name (a source's entry's rules: lower-case words of letters and digits joined by single dashes, at most 32 characters), the series and target as a manifest gives them, the sequence number in decimal without a leading zero, and the time of publishing in UTC, to the second, in exactly that form, which sorts as the times do.
- **A version's line** gives the package's name, the version, the archive's name and the SHA-256 of its bytes, in lower-case hexadecimal. The archive is beside the index, and its name is the one that `make-package` gives it, the package's name in lower case with a dash for each dot and underscore, then `-`, the version and `.zip`, so each version names exactly one path.
- **A withdrawn version** adds `withdrawn`, the version that replaces it, which the index lists in the same major, or `-` while there is none, and the reason, which is the rest of the line: printable ASCII, at most 200 characters, not starting or ending with a space.
- **A package's `about` and `keywords` lines** follow its version lines (amended by #2421): its summary and its keywords, separated by spaces, as the manifest gives them (section 1), from its newest version that isn't withdrawn, or its newest if every version is. So searching a source (`florist search`, above) and its pages (#2422, below) need only the index. They change only in an index that adds a version of that package or withdraws its newest one. An index made before #2421 has neither line, and `check-index` reads it, as the old index, with neither.
- **The lines are sorted** by the package's name, as bytes, and then by version (section 9), each once, with the package's `about` and `keywords` lines after its versions, so one index has exactly one form, and the same versions always give the same bytes.
- **`scripts/make-index`** writes the next index, adding archives that it has checked against their manifests and their own signatures, which must be by the index's key, and withdrawing versions, with a sequence number one higher; it signs with a release or nightly key, never a test key. **`scripts/check-index OLD NEW`** refuses a new index that does anything to the old one other than add versions and withdraw them, with a sequence number exactly one higher and a time of publishing no earlier. A withdrawn version keeps its reason, and gains a replacement only once. A package's `about` and `keywords` lines agree with the manifest of the version that they are taken from, when its archive is beside the index (amended by #2421). Only a nightly version more than thirty days older than the new index may be dropped, and never a package's newest in a major unless it is withdrawn (amended by #2454), which a release never is (`rose-nightly`, below). `Rose.Packages.Indexes` reads an index on Rose by the same rules, and the host tests check that the two agree.

#### The `rose` source (#2087)

The Rose project's own source is `rose`, at `http://rose-os.org/packages/`, and the florist package's defaults name it with the release key.

- **It is served over plain `http`,** on port 80, as `/nightly/` already is, so that a Rose system without TLS can read it. The same files are served over `https` for browsers. An archive never changes once published, so the server can say that it may be cached for ever, and an index may be cached only briefly.
- **The release key signs it,** and is kept offline, on the maintainer's own machine, with a backup offline too. It is never on the build servers, in CI or in a repository, so neither a build server nor an account that can push to the repository can sign a package that every Rose system trusts. Its public half is in the tree, and a release build puts it among `packages`'s trusted keys and in the `rose` source's entry. A build that isn't a release trusts it too, with its own test key.
- **Signing is a step that the maintainer takes by hand,** at a release. The build makes each archive and signs it with its test key, as now. The signing step checks each archive against its manifest and replaces its `signature` with one by the release key, which changes nothing else, since the signature signs only the manifest (section 1). It then adds the new versions to the index, with a sequence number one higher, and signs the index. It needs only Python and the archives, as `make-package` does, so it runs on the machine that holds the key. Withdrawing a version is the same step, with no new archive.
- **Publishing checks before it uploads.** `make publish-packages` refuses an archive whose path is already published with other bytes, and an index that does anything to the published one other than add versions and mark versions withdrawn, with a sequence number one higher.
- **The steps, as the tree has them** (#2087). The maintainer signs the archives with `scripts/sign-packages`, and on the same machine makes the next index with `scripts/make-index`, in a copy of the published `packages/SERIES/TARGET` directory; a series' first index is `make-index --new rose SERIES TARGET`, with its archives. `make PACKAGES=DIRECTORY publish-packages`, on the server that serves rose-os.org, runs `scripts/publish-packages`, which checks the directory with `check-index` against the published index and the release keys, then copies the new archives, the signature and the index into place, each by a rename.
- **A source has pages for people** (amended by #2422). Beside each index, `index.html` lists each package, with its newest version, its summary and its keywords, its versions with their archives and SHA-256, and its withdrawn versions with their reasons and replacements; `packages/index.html` lists the series and targets, and every package across them. `scripts/make-index-pages` writes them from the signed indexes alone, so a page never shows what `florist` wouldn't, and `publish-packages` runs it after it puts an index in place. The pages are plain HTML, with no scripts, and aren't signed: `florist` never reads them. `rose-nightly` has the same, marked as nightly builds.
- **A program outside the core publishes to `rose` the same way** (section 8). Leander's repository builds its archive with a test key, and the maintainer signs it with the release key when publishing it. A key for each publisher can come later: the signature already names its key.
- **A next key is trusted before it is used.** Each release trusts the current release key and the next, whose private half is kept offline as well, so a lost or retired key is replaced by one that installed systems already trust. An update boot (ADR 0031) removes a key that is no longer trusted.

#### The `rose-nightly` source (#2087)

Every nightly build publishes its packages to a second source, `rose-nightly`, at `http://rose-os.org/nightly/packages/`, beside the nightly ISOs.

- **It has its own key,** kept on the server that builds the nightlies, outside the build's clone. It is a key that only nightly installs trust: the florist package's defaults on a nightly ISO list `rose-nightly` and then `rose`, and on a release ISO only `rose`. A stolen nightly key reaches only nightly installs.
- **It publishes `-dev` versions with the build's date** (section 9), such as `0.1.1-dev.20270103`, so each version still names one archive. A night publishes a new version of a package only when its files differ from those of the last version that it published.
- **Its index has a longest age of seven days** (above), so a nightly install notices when the nightly build stops.
- **It may drop versions older than thirty days,** but never a package's newest version in a major that isn't withdrawn (amended by #2454). A nightly is not a promise, and the source must not grow without end; `rose` never drops anything. A package that doesn't change keeps its last version, so it doesn't leave the source; to retire a package from `rose-nightly`, withdraw it, and its versions are dropped once they are old enough.
- **It tests the pipeline every night:** the build, the signing, the index and the publishing, as a release will use them.
- **The steps, as the tree has them** (#2087). `make NIGHTLY=yes` gives the packages their nightly versions. `make NIGHTLY=yes nightly-packages`, given the nightly key's private file, runs `scripts/nightly-packages`, which leaves out each package whose manifest is the same as that of the newest version of its major in `rose-nightly` but for the version, signs the others again with the nightly key, and makes the next index with `make-index --drop-old-nightlies`. The index is made every night, even with nothing added, so that its time of publishing is new. `make NIGHTLY=yes publish-packages` publishes it as `rose` is published, and removes the archives of the versions that it drops.

### 8. The install media installs packages

The build makes each package outside the base system as an archive, and the install media carries them in `/rose/install/packages`.

- **The install list gains the category `package`,** with the action `install`. Init gives each archive to `packages` for the system layer, after the base commands are installed. The package's own install-list lines, its commands and each of its library files, go. The line names the archive without a version, `game-aragain  package  install` for `/rose/install/packages/game-aragain.zip`, since the version is in its manifest (#2079).
- **The first package that the media installs is aragain** (amended by #2079). aragain is one command, with no library role, and nothing depends on it, and it is among ADR 0076's first programs to leave the core. Its package is `Game.Aragain` (amended by #2397: it was `Games.Aragain`; section 9), so its qualified name is `game.aragain.aragain`, and the command is still `aragain`; Zork I stays in the base library. Its version is 0.3.0, so its major is 0.3, and its sources, the package's IDL with them, were in `src/packages/game-aragain`, as delve's are (amended by #2271), until aragain left the core (ADR 0076). **aragain has left the core and the media** (amended by #2243). Its own repository builds its archive against the Rose SDK; a release is signed with the release key and published to `rose`, and the nightly build makes it against the night's SDK and publishes it to `rose-nightly` with the media's packages. It is installed from a source, with `florist install aragain` once florist reads sources (#2390), so delve's is now the first package that the media installs. Leander becomes a package together with trellis (#2081), rather than first: while trellis is in the base system, it reads Leander's modules, and a Leander package before then would be a package that the base system needs, if only for a while.
- **The second is delve's, `Game.Delve`** (#2239), with two commands, `delve` and `delve_map`, whose qualified names are `game.delve.delve` and `game.delve.delve_map`. Its version is 0.1.0, so its major is 0.1, and its archive in `system/packages` is `game-delve-0.1-0.1.0.zip`, a major below 1.0.0, as aragain's is. Its sources, the package's IDL with them, are in a directory of their own, `src/packages/game-delve`, not in `src/utilities` and `interfaces/`, so that the package can leave the core (ADR 0076) without changing it.
- **The third is kilo's, `Editor.Kilo`** (#2247), the editor, with the command `kilo`, whose qualified name is `editor.kilo.kilo`. Its version is 0.1.0, so its archive is `editor-kilo-0.1-0.1.0.zip`. Its sources are in `src/packages/editor-kilo`, and its parent package, `Editor`, is in `interfaces/`, as `Game` is; `Rose.Core.Editors` is gone.
- **The base system never needs a package.** A base command doesn't declare a package's library role, link against a package or launch a package's command by a cap that it was given at install. `make check-install-list` refuses one that does. The base system then installs, restores and updates without any package, and a package can always be removed.
- **The display is one package, `Display.Trellis`** (amended by #2295; #2081). Its sources are in `src/packages/display-trellis`, and it holds the display server, `trellis`, and the programs that only run on it: `window-terminal`, `memory_surface`, `dial`, `label`, `button` and `notes`. Its library holds trellis's own Haskell modules, `Trellis.hs` and `Trellis/Host.hs`, not Leander's, the display's default settings (`display/settings/...`, section 1) and the notes demo. Every `display_only` line leaves the install list. It needs `Language.Leander`, and `trellis` declares both `Language.Leander_Library`, for the major of Leander that it was built against, and the package's own library role, so that its scripts are compiled against both (ADR 0062, section 2). Its commands leave `Rose.Core`, so their qualified names change, as `display.trellis.trellis`, and their short names don't. It provides the `display` point with `trellis` (section 11).
- **The console finds the display server through the system's layer,** not by a launch cap that the installer gives it (#655), and not by the name `trellis` (amended by #2295). Each time it starts the display, it asks the system's packages for the provider of the `display` point (section 11). **A text-only system is one whose system layer provides no `display`** (#2246, finding 5), so the install's `text-only` choice is the choice not to install `Display.Trellis`, and the update boot tells a text-only system by that (#1941). The display can be installed later, with `sudo packages florist install`, and its fixes reach a system with `florist update`, without an update boot.
- **Test installs install the packages that the tests need.** `run_self_tests` declares Leander's library role. It is a test program, not part of the base system, and a test install has the packages. Without one, it is given the null directory (ADR 0062, section 3), and the tests that need it fail and say why.
- **The update boot updates the system's packages** from the media, the way `florist update` does, but only to a newer version of an installed major, or by adding a new major beside the old one: it never replaces a newer version that `florist` installed (section 10). It leaves each user's packages alone. Like `exec` and the registry, `packages` is reached on the update boot by its interface's endpoint (ADR 0031, section 4). Amended by #2088:
  - **It offers each archive, and the system's layer decides.** `Packages.Maintenance.Offer` checks an archive as `Install` does, and then updates the major, as `Update` would, if the archive is newer than the version that the layer has, or installs it, as `Install` would, if it is a new major of a package that the layer has. Otherwise it changes nothing, and says why: the version is current, a newer one is installed, the major is held, or the layer has no major of the package. restore-install writes a line for each archive, with what was done or why it was left. The layer reads the manifest, which restore-install can't, so the rules are in one place.
  - **A package that the system doesn't have stays out.** A package that the install left out, or that an administrator removed, isn't installed again at each update. A text-only system is one without `Display.Trellis` (above), so the update leaves the display out with no rule of its own. A package that is new in a release is installed with `sudo packages florist install`, as any other package is.
  - **The packages are offered last,** after the servers are replaced (ADR 0032), so that the new version of `packages` makes the checks. restore-install finds the restored `packages` process by name, since the rights broker serves `Packages.Maintenance` too. An old `packages` that couldn't be replaced, and has no `Offer`, leaves the packages unchanged, and the update says so.
- **`Rose.Core` is the base system** (amended by #2397). Every base command is in it, so its library is what base commands read, as `//state` over their package state (ADR 0060), and the library has nothing in it that isn't the base system's. What is in it now goes where it belongs:
  - **The sign-in page** (`login.html`, `login.css`) and **ntp's default servers** (`ntp-servers`, ADR 0072, section 5) stay. They are read by base commands, login and ntp, and are updated with them. Each command's files are in a directory of its own in the package's library, `rose/core/login/` and `rose/core/ntp/`, so that the library says whose each file is.
  - **The trust anchors** of `https` (`roots.pem`, ADR 0071, section 3) become a package of their own, `Network.TLS_Roots`, so that a new root bundle reaches a system with `florist update`, as often as the roots change, and not only with a release of Rose. The media installs it. Petal's `https` scheme reads the newest major that the system's layer has, `//library/network/tls-roots/1/roots.pem`, and refuses an `https` URL, saying that the package isn't installed, when there is none, so the base system doesn't need the package: it installs, restores and updates without it, as the rule above says, and only `https` waits for it.
  - **The notes demo** is the display's, in `Display.Trellis` (above), and `rose-core-demos` goes.
  - **The tests' files** are `Rose.Core.Tests`, a package of the base system that only a test install has, in `library/rose/core/tests`.
  - **The system's time zone,** which zones keeps in `rose-core/settings` (ADR 0079, section 8), leaves the library, which is read-only (#2338).
- **This is how Leander gets out of the core.** Leander's repository builds `language-leander-<version>.zip` against the SDK (ADR 0076, step 4), and its releases publish it to the `rose` source. The core's Makefile pins a release of the archive and copies it to the media, not the source.

### 9. Versions

A package's version says what changed in what the package promises. The promise is:

- the signature of each command: its name, its arguments, their types and modes, and its roles;
- the files of its library, by path, which the programs of other packages may read (a Haskell module, a Scheme library);
- its exports (ADR 0029, section 5);
- the format of its state, which the user keeps across updates (ADR 0040);
- the compiled images among its library files, such as Leander's `.skix`, and their format, where other packages compile against them (amended by #2246).

**A version is MAJOR.MINOR.PATCH,** with an optional `-rcN` for a release candidate, as Rose's own releases have. A build that isn't a release is `-dev`, and a nightly build is `-dev.YYYYMMDD`, with the build's date, which `rose-nightly` publishes (section 7; amended by #2087). They come before the release candidates of the same version: `1.6.0-dev` < `1.6.0-dev.20270103` < `1.6.0-rc1` < `1.6.0`. The release key never signs a `-dev` version, and the nightly key signs only `-dev.YYYYMMDD` versions.

| Change | What it may do |
|---|---|
| PATCH | Nothing to the promise. Fixes only. |
| MINOR | Add to the promise: new commands, new arguments with defaults, new library files, new exports. Nothing is removed, renamed or changed in type. |
| MAJOR | Anything. |

- **Below 1.0.0, MINOR is the major.** `0.4.x` to `0.5.0` may change anything, and `0.4.1` to `0.4.2` only fixes. This is the rule that Rose's own series follow (ADR 0031, section 2). In what follows, a package's *major* is its first number, or `0.MINOR` below 1.0.0.
- **The rule is checked where it can be.** `make-package` compares a package with its previous release in the same major, as `check-interface-positions` does for interfaces: the commands' signatures, from their metadata, and the library's paths and exports. A PATCH or MINOR release that removes or changes one is refused. What a library file means can't be checked, and is the packager's promise.
- **What is compared** (#2072): a command's qualified name, roles, streams and type parameters, and each argument's name, type, mode, interfaces, default, short name and what it carries, and the order of the positional arguments; the library's paths; and the state version, which never goes down. A MINOR release may add commands, arguments with defaults, roles and library files, and a PATCH release adds nothing, its state version included. Help text and where an argument goes in the launch call aren't part of the promise. Exports join the comparison when IDL gains the `Exports` aspect (ADR 0029, section 5). `make PREVIOUS_PACKAGES=DIR` checks each package against the published releases in DIR.
- **A release candidate is installed only when it is named,** `florist install leander@1.6.0-rc1`, or when a source's settings say to offer them. It comes before its release: `1.6.0-rc1` < `1.6.0`.
- **A version names one archive.** A package's name, version and key name exactly one manifest. A source never publishes other bytes under a version that it has published, and `florist` refuses an index whose hash for an installed version differs from the installed archive's.
- **A package's version is its own,** and says nothing about the Rose series. A release can have an archive for each series and target that it supports. The index lists each, and `florist` takes the one for the running series and target.

**Each major is a package of its own in a layer.** Leander 1 and Leander 2 are two entries in a layer's table, and both can be installed, as Go treats a module's version 2 as another module. The major is part of every name through which two versions could meet:

- **The library directory** is the major's directory below the package's (below): `library/language/leander/1`. ADR 0062 is amended: a library role names a major as well as a package, and it is the major that the command was built against, which idle writes into the command's metadata beside the package. A command built against Leander 1 reads Leander 1's modules, whichever majors are installed.
- **The state directory** is `home/package-state/language/leander/1`, named in the same way (ADR 0040 is amended). Two majors never share state, so a user can run both.
- **The cache** (ADR 0060) and **exports** (ADR 0029) are a major's own too.
- **Commands:** the newest installed major gets the short name, `leander`. An older major is run as `leander@1`, or by its qualified name.
- **Exec's names** include the major, with the layer and the version (section 2).

**A package's name is a path of directories** (amended by #2397). Each part of the name is a directory, in lower case with `-` for `_`, and the major is a directory below the package's: `Language.Leander` major 1 is `language/leander/1`, `Game.Aragain` major 0.3 is `game/aragain/0.3`, and `Rose.Core.Package_Test` major 2 is `rose/core/package-test/2`. The same path names the library directory, below `library`, and the state directory, below `home/package-state`.

- **A package's directory holds its majors,** so `//library/language/leander` lists the majors that the system has, and `Previous_Package_State` (below) and `florist forget` find a package's majors by listing one directory. A major's name always starts with a digit, and the last part of a package's name never does (an IDL name starts with a letter), so a major never meets a package below its parent: `rose/core/1` and `rose/core/tests` can't be confused.
- **A package of the base system has no major,** and its files are in its own directory: `library/rose/core/login/login.html`, and `home/package-state/rose/core`. The directories of packages below it, such as `rose/core/tests`, are beside its files, so a base package's library can't have a top-level entry with the name of a package below it, which `make check-install-list` refuses.
- **The parts above a package are groups,** directories that hold only packages' directories: `language`, `game`, `rose`. `packages` makes a group's directory in `library` when it links the first major below it, and removes it when it unlinks the last, and petal makes the state directories that a command's roles need, the groups' with them. Nothing else is ever in a group's directory.
- **A group is a singular noun,** or a name: `Language`, `Game`, `Editor`, `Display`, `Network`, `Rose`. A plural is often the more accurate name for a directory of peers, but not every group has one (`Rose.Core`, `UI.Html`), and a rule that always applies is worth more than one that has to be judged for each new group. `Games.Aragain`, `Games.Delve` and `Editors.Kilo` become `Game.Aragain`, `Game.Delve` and `Editor.Kilo`, before 0.6.0 ships any of them.
- **An archive's file name is unchanged:** it is one file in `system/packages`, named `<package>-<major>-<version>.zip` with `-` for each `.` and `_`, as `language-leander-1-1.5.0.zip`. So is exec's name for a program, `s:language-leander-1:1.5.0:leander` (section 2), which is a name and not a path.
- **Two names meet when they give one archive name** (amended by #2341). An archive's name and exec's names fold the package's name to lower case, with `-` for both `.` and `_`, so `Kilo` and `kilo` give `kilo`, and `Foo.Bar` and `Foo_Bar` give `foo-bar`:
  - **Case doesn't count in a package's name.** A package's name is an IDL name, in which case doesn't count, so `Editor.Kilo` and `editor.KILO` are one package, everywhere that `packages` and `florist` compare names: a second install is the same package's, refused as any second install of a major is, or from another key, as another publisher's. An update keeps the name that the major was installed with.
  - **Names that differ by more than case, and give one archive name, can't both be installed:** in one layer, or in a user's beside the system's. `packages` refuses the second, naming the first. Folding them into one package instead would make `Foo_Bar` an update of `Foo.Bar`, whose library and state directories differ (`foo-bar` and `foo/bar`). An index that lists two such names is refused by `make-index`, `check-index` and `Rose.Packages.Indexes` alike, since their archives would have one name.
  - **A full name wins over a last part.** `florist` names a package by its full name or the last part of it (section 6). With `Editor.Kilo` and a package named `Kilo` both installed, or both in an index, `kilo` names `Kilo`, and only a last part that no full name matches is looked for.

**A new major can take the previous major's state.** A package that wants it declares the role `Files.Previous_Package_State : Files.Directory`. Petal binds it to the state directory of the newest older major that the user has, read-only, or to the null directory, so the new major's first run can convert what it finds. The old state is left as it was, for the old major and for going back.

**A dependency names a major and a lowest version.** `Language.Leander 1.4` in a manifest means major 1, at least 1.4.0. There are no exact pins, no upper bounds and no other ranges. A package that needs one patch, not a later one, is a package that broke the rule above.

**Choosing versions needs no search.** Within a major, a MINOR or PATCH release only adds, so the newest installed version of a major satisfies every dependent that names that major with a lowest version at or below it. `florist` takes, for each major that something needs, the highest of the lowest versions, and installs the newest published version of that major. It is never older than that highest minimum, and always fits. This is Go's minimal version selection, with one difference: Go builds with the highest minimum itself, for builds that can be repeated, while `florist` installs the newest release in the major, because an installed system is meant to get fixes, and the promise above is what makes that safe.

**The state version is separate.** A manifest gives the version of its state's format, a number that only goes up within a major, and may go up in any release. A program converts older state when it first runs, and refuses state with a newer state version than its own, saying which version of the package wrote it, so an older version never misreads newer state.

**A compiled image belongs to its major** (amended by #2246). Another package's images can be compiled against a package's images, as trellis's `Trellis.skix` is against Leander's `Prelude.skix`, and a program can link the package's run-time system, as trellis links Leander's. Neither is checked by `make-package`, which compares only paths and signatures. So a MINOR or PATCH release reads every image that an earlier release of its major wrote, and every image compiled against one, and changes the image format or an image that others compile against only in a new major. An image records its format and the images that it was compiled against, so that a mismatch is refused, with the versions that wrote each, and never misread.

**Going back is deliberate.** `florist install leander@1.4.0` installs an older version in its major, with a warning, and is refused for a user whose state for that major is newer than 1.4.0's state version, until they `florist forget leander@1` or keep a copy. For the system, `packages` can't see users' state, and the program's own refusal protects it.

**A publisher can withdraw a release.** `make-package` can't check what a file or a command means, so a release can keep every signature and still break the packages that depend on it. The publisher then marks the version as withdrawn in its signed index (section 7), with a reason and, once there is one, the version that fixes it.

- **`florist` never chooses a withdrawn version** for an install or an update. In choosing versions (above), the newest version of a major is the newest that isn't withdrawn, and a dependent whose lowest version is withdrawn is met by the next version up that isn't.
- **Where a withdrawn version is installed,** `florist` says so, with the reason, and `florist update` replaces it with the newest version that isn't withdrawn, even an older one, as long as every dependent's lowest version still allows it. For a user whose state the withdrawn version has already converted, the older version refuses that state (above), and the user waits for the fixed version, which `florist` says.
- **Withdrawing deletes nothing.** The archive stays published, so a system that has it can still be checked against the index, and a hold (below) can keep it. Only `rose-nightly` drops old versions (section 7).
- **It is the only change to a published version.** A version names one archive, and its record never changes otherwise.

**A hold keeps a package where it is.** `florist hold leander@1.5.1` keeps Leander's major 1 at 1.5.1 in the user's own layer, and `sudo packages florist hold leander@1.5.1` does it in the system's. `florist update` skips a held major and says so, and `florist unhold leander@1` ends the hold. **A hold keeps only the version installed** (amended by #2086): `florist hold leander@1.5.1` is refused while 1.5.0 is installed, since holding another version would be an install or an update as well, which the user asks for first. `florist list` marks a held major.

- **A layer can't see the layers after it** (amended by #2086). The system's packages don't know which of them a user's package needs, so `sudo packages florist remove` can remove a major that one needs, and a withdrawn version's replacement can take it below the version that one needs. Each `florist` run on a user's packages checks each of their needs against the user's packages and the system's, and writes each one that isn't met, with the two ways out: `florist install` what is needed, for the user alone, or `florist remove` what needs it.

- **A hold is a decision by the person who saw the problem,** about their own layer. It is never written into a manifest, so it never holds anyone else back.
- **A hold can keep a withdrawn version.** `florist` still says that it is withdrawn.
- **The update boot keeps the system's holds,** as `florist update` does.

### 10. Conflicts

**A diamond doesn't conflict.** If A needs C 1 and B needs C 2, both majors of C are installed, and A and B each get the one that they name. Nothing in Rose makes the two meet:

- each program is linked on its own, so no two programs share C's code;
- a dependency reached through an installed argument is bound at install to one exact version, which exec keeps while anything uses it (ADR 0029, section 6);
- library roles, state, caches and exports are named with their major (section 9);
- within a major, choosing versions can't fail (section 9).

Most package managers keep one version of each package and search for a set of versions that every range accepts, which is NP-complete in general. With arbitrary ranges, a diamond whose ends disagree can only fail, however clearly it is reported. Keeping every version apart, as Nix does, removes the conflict, but makes every version a separate install and leaves shared state to the program. This design takes the middle way: apart by major, where the promise allows changes, and one version within a major, where it doesn't.

What is left, and what happens:

- **A version that the sources don't have.** A lowest version higher than any published one, or one with no archive for the running series or target, is refused before anything changes, naming the package, the version and what needs it.
- **Two versions that must meet.** That happens only where a package serves something that other packages use: an interface of its own, or a persistent process (section 12). There are none yet. When there are, the decision that allows them says how two majors of a server meet, and until then, it is a refusal that names both dependents.
- **A system change leaves a user's package without its dependency.** An update within a major never does this, by the promise. Removing a major for the system can, and it never fails because of a user's package: one user can't stop an administrator, and `packages` doesn't tell an administrator what users have installed for themselves. The user's table marks the dependent as unmet, and the user's next `florist` says so, with two ways out: update the dependent, or install the major that it needs for themselves, which sits beside the system's.
- **A user wants another version of a system package's major.** A user's own copy of a package's major is visible to that user instead of the system's (section 2), newer or older, if the same key signed it. That is how a user tries a release candidate, or keeps an older version, without changing anything for anyone else. Another major isn't a conflict at all: it is installed beside the system's.
- **Two publishers use one name.** A package is its name and its key. An update must be signed by the key that signed the installed version, and a package with the same name and another key is a different package: it is refused, naming both keys, in the layer that has the first and in the user layer above a system copy. Changing publisher is a remove and an install. A publisher that changes its key signs the new key with the old one, in the manifest of the first release with the new key, and `florist` accepts it as the same publisher.
- **Two packages have a command with the same name.** In one layer, the first installed keeps the short name, and the other is run by its qualified name, with ADR 0002's warning. When the first is removed, the short name goes to the other, and `florist` says so. Across layers, section 2's order decides. Two majors of one package aren't two packages: the newest major has the short name (section 9).
- **Majors that nothing needs.** Installing a new major leaves the old one, since a dependent or a user's state may still need it. `florist list` shows which majors no package in the layer needs, and `florist remove leander@1` removes one. Removing a major is refused while a package in the same layer needs it.
- **The install media has a different version.** The update boot installs a version from the media only when it is newer than the installed version of its major. A new major on the media is installed beside the old one, and nothing is removed. It never goes back to an older version, and so never breaks a dependent. It skips a held major. Amended by #2088: it can't tell a withdrawn version, since only a source's index says that a version is withdrawn, the update boot reaches no source, and `packages` keeps only each index's sequence number and hash. A release's media is never made with a version that is withdrawn then, and if one is withdrawn later, the next `florist update` replaces it (section 9).
- **A hold below what a dependent needs.** Installing or updating a package that needs a later version of a held major is refused, naming the hold, and the user decides which to give up.

### 11. A package can change the base system (#2295)

Installing `Display.Trellis` changes how every user signs in and what the lock screen shows: the sign-in page and the lock are drawn on the display (ADR 0067), not at the text console. Removing it changes them back. A package that changes the base system's behaviour is managed, not something that the base notices by accident.

- **The base system defines the points where a package can change it.** A point has a short name, the interface that its provider serves, the base program that looks for it and when, and what it changes, in words, which are the base system's. The table is in the base system, in a library unit that `packages`, `florist` and the program that looks all use, and a package can't add a point: a new point comes with the base program that looks for it, in the decision that adds it. There is one point now:

  | Point | Provider | Looked for | What it changes |
  |---|---|---|---|
  | `display` | a command that serves `Screens.Display` on a root surface | by the console, each time it starts the display: at the install, at a restore, and at Ctrl+Alt+D | "sign-in, the lock screen and each session are on the display, from the next time the display starts" |

  The sign-in and the lock follow from the display because they already come from it: the console makes the sign-in surface on the display server, and `lock` and the supervisor get it from the console (ADR 0067, section 3). They need no points of their own.
- **A package says what it provides,** with a `provides <point> <command>` line in its manifest (section 1). `make-package` and `packages` both check that the point is one that the base defines and that the command's signature serves its interface, and refuse it otherwise. Base programs never name a package or a package's command.
- **The base looks at a point only when the table says,** by asking the system's layer: `Packages.Installed` gains a function that gives the chosen provider of a point as a launch cap, and fails when the layer has none. The base never finds a provider by watching for a file, or by being told that a package arrived: what a package changes takes effect at the next time that the base looks, which is a time that a user can expect.
- **When there is no provider, the base does what it does without one.** For `display`, the console stays on the screen's surface, and sign-in and the lock are the text console's, as when trellis fails to start now (ADR 0067, section 1). So removing a provider, or an update that drops a `provides` line, puts the base back at the same points, and never leaves it without a way to sign in.
- **Only the system's packages provide points.** A point changes what every user gets, so installing a package that provides one is installing it for everyone, which needs `sudo packages` (section 4). A user's own package with a `provides` line is refused, naming the point; ADR 0077's install for oneself stays unprivileged, because it can't change the base.
- **When two packages provide a point, the administrator chooses.** `packages` records the chosen provider of each point, a package and a major, with the system layer's table, so a restore keeps it. The first package installed that provides a point is chosen. Installing a second, `florist` says which package is chosen and asks whether to choose the new one instead, `Use Display.Other for the display instead of Display.Trellis? [y/N]`, and with `--yes` it keeps the one chosen, since a choice that changes how everyone signs in is never made by default. `sudo packages florist use display Display.Other` chooses later, and `florist list` marks each package's points and whether it is chosen. The change, like an install, takes effect when the base next looks.
- **Removing a provider is allowed while it runs.** `florist` says what the removal changes before it asks, in the point's words: the display that is running goes on, and from the next time the display starts, sign-in and the lock are the text console's, or another installed provider's, which becomes the chosen one, and `florist` names it.
- **A provider's persistent server isn't replaced while it runs** (#2246, finding 1). `florist update`, and the update boot once #2088 is done, install a new version as section 6 says, with `Exec.Update`, so the running process goes on with the old code, and the new version starts the next time the base starts it: for `display`, the next time the display starts. Replacing it in place, as the update boot replaces the base system's persistent processes (ADR 0031, section 5), would need the package's server to take part in the base's order of replacement, which section 12 leaves for later.
- **`florist` says what an install changes, before it asks.** For each point that a package provides, it prints the point's words, and whether the package will be chosen: `provides the display: sign-in, the lock screen and each session are on the display, from the next time the display starts`. A package can't describe its own effect, so it can't understate it.

### 12. Not yet

- **Persistent processes and drivers.** A package's server that the base starts at a point is a command (section 11), and isn't replaced while it runs. A package that starts a server of its own at install needs install-time wiring and a place in the update boot's order of replacement (ADR 0031, section 5), and a driver needs device caps. These come after the commands work, in their own decision.
- **A package's own interfaces.** A package that declares an interface needs endpoint ids that don't collide with the core's or another package's. For now a package uses the SDK's interfaces only (ADR 0076, section 2).
- **Libraries within a language.** If Leander grows Haskell libraries that programs combine into one compiled program, those libraries share types and instances, so a program needs one version of each, a solver to find them, and ranges to guide it, as Cabal has. That would be a package manager for Leander, working inside a `florist` package's library and state. It is not `florist`'s business, and this decision doesn't make it.

## Example: Leander

Leander is the example because it has a library and a state; it becomes a package together with trellis (#2081), and the first package that the install media installs is aragain, `Game.Aragain` (amended by #2079). The second is delve, `Game.Delve`, with two commands (#2239), and the third kilo, `Editor.Kilo` (#2247).

```
$ florist install leander
language.leander 1.5.0, from rose
  leander    Standard_Input, Standard_Output, Standard_Error, Console,
             Package_State (home/package-state/language/leander/1),
             Package_Library (library/language/leander/1)
signed by rose (key 3f9a...c2); built for 0.6.0
install for you? [y/N] y
installed language.leander 1.5.0
$ leander --version
leander (Language.Leander) 1.5.0
$ sudo packages florist update
language.leander: 1.4.0 → 1.5.0
update for everyone? [y/N] y
updated language.leander to 1.5.0
```

## Consequences

- A program outside the base system can be released, installed and updated without a core PR. ADR 0076's criterion 4 can be met.
- Installing for oneself is ordinary and safe, as it can't be on a system where a program has its user's authority. Privilege is needed only to change what every user sees.
- The install list gets shorter. A package's files are in its archive, not in the core's install list and Makefile.
- A package is one file wherever it is installed, which makes uninstalling and backing up simple. Reading the library goes through the zip command, which costs a little more than reading a file; stored entries keep it small.
- `packages` is one more persistent process that must be replaceable (ADR 0032), with its tables as its state.
- `Exec` needs two additions: installing into a bank that the caller gives, and retiring a program by name without a new version. The user server needs a bank for the user's packages.
- Petal's `Commands.Find_Command` comes from `packages`, not the registry, so every command lookup goes through one more process. The base layer is looked up first, so the common case adds one call.
- What a user installs uses their storage, and a user with a bank limit can't fill the system with packages.
- The display becomes optional software: a text-only system is one without the display package, the display can be added after the install, and trellis can be updated without an update boot, taking effect when the display next starts (#2295).
- A package can change what every user gets, at points that the base system defines and describes, and only as a system package. The base always has its own behaviour to go back to, so every such package can be removed. Each new point is a decision of its own.
- A package's version is a promise that `make-package` checks, as Rose's interfaces are. A packager who wants to break it has to say so with a new major version, and a user's `florist update` never takes a new major without being asked.
- A diamond of dependencies never conflicts, and choosing versions needs no solver: majors sit side by side, and within a major the newest version fits every dependent. The price is that a layer can hold several majors of a package, each with its own library directory and each user's own state, until someone removes the ones that nothing needs.
- Two majors of one package never share state, so a user can run both. A package that wants its users' state to follow it to a new major has to import it (`Previous_Package_State`), and the old major's state is kept until the user forgets it.
- A release that breaks its dependents is fixed where the problem is known: its publisher withdraws it, once, for everyone, and a user who meets it holds the package in their own layer. No manifest is edited after it is published, and no dependent has to guess in advance which versions will break it.
- Packages come from rose-os.org without TLS, and a release's key never touches a machine that the network or a repository can reach. The cost is a step by hand at each release, and a refused install for a user whose `florist` once read a newer index than the one it is given.
- `//library` and each user's `package-state` are trees, with a directory for each group, each package and each major, rather than one flat directory of dashed names, so a package's majors are listed in one place, and a group's directory lists only packages (#2397). Paths are a level or two deeper, and a major's directory has a bare number for a name, which its parent explains.
- `Rose.Core`'s library has only the base system's files, each command's in a directory of its own. The trust anchors are a package, so they can be updated without a release, and `https` needs that package (section 8).
- ADR 0040 is amended three times, for state for each major, for uninstalling (its section 7) and for the path of a package's state, ADR 0060 once, for the path of a package's library, ADR 0062 twice, for a library role that names a major and for its path, and ADR 0050 once, since `packages` can now add to `library` after the install (its section 6). ADR 0051 is amended once, for a program's default settings in its package (section 1; #2246).

## Alternatives considered

- **Unpack each package into `library`.** This is how the install media works today. It makes uninstalling a walk of the tree, leaves a half-unpacked package after a failure, and gives a user's own install no place to unpack to that the user can't change underneath the program anyway. The archive is already a directory (ADR 0074).
- **Installing needs privilege, as on Unix.** Rejected: on Rose an installed program has no authority from being installed, so there is nothing for the privilege to protect, except what other users see. Asking for it anyway would teach users to elevate for things that don't need it.
- **The user's packages first in the lookup, as a search path.** Rejected: a user's own `date` would then be the one that `sudo time date` runs. Names in earlier layers win, with the one exception of the same package from the same publisher.
- **One version of each package, and a solver** (apt, pip, Cargo within a major, Dart's pub with PubGrub). Rejected: with arbitrary ranges, finding a set of versions that every range accepts is NP-complete (the EDOS project's result, and Russ Cox's "Version SAT"), and a diamond whose ends disagree can only fail. The best of these, PubGrub, explains the failure well, but it is still a failure. Section 9's promise makes the search unnecessary within a major, and majors side by side remove the failure.
- **Every version apart** (Nix and Guix, npm's nested copies). Every dependent is bound to the exact version that it was built with, so nothing conflicts. Rose's installed arguments already work this way (ADR 0029, section 6). Taken for majors and not for every version: a fix in a library within a major should reach every dependent without reinstalling each, which only works if the dependents share the newest version. Nix also leaves state to the program, which is the one place where two versions really do meet.
- **Majors as separate packages, with minimal version selection** (Go modules, and Cargo across majors). This is what section 9 takes, with one change: `florist` installs the newest version in a major, not the highest minimum, because an installed system should get fixes, and Go's reason for the minimum, builds that repeat, is about building and not about installing.
- **Several versions visible within a major.** Rejected: every command name and every library path would need a full version in it, and versions within a major don't differ in what they promise. A user who needs another version of a major than the system's installs it for themselves (section 10).
- **Version ranges with upper bounds, as Cabal has** (Haskell's Package Versioning Policy). Rejected. Cabal needs one version of each library in a build plan, because types and instances cross package boundaries, so it needs a solver, and ranges to guide it. An upper bound is a prediction, made when a package is released, about versions that don't exist yet, and the Haskell world's experience is that the prediction is usually too cautious. That led to releases that only widen bounds, to Hackage's metadata revisions, which edit the bounds of published packages after the fact, and to curated snapshots (Stackage), which find versions that work together. Cabal 2.0's `^>=` operator, the recommended way to write a PVP dependency, means what a dependency means here: this version or later, below the next major. (The PVP's major is two numbers, A.B; here it is one, or 0.MINOR below 1.0.0.) The rest of what upper bounds are for, a release that turns out to break its dependents, is answered better after the fact, by the people who know: the publisher withdraws the release, and a user who sees the problem holds the package (section 9).
- **Exact pins and arbitrary ranges in dependencies.** Rejected: they let one package hold every other back, they bring back the search, and they hide a package that broke its version's promise. One rule for what a version may change, checked by `make-package`, lets every dependency be a major and a lowest version.
- **Force an install past a conflict.** Rejected: with majors side by side, the refusals left (section 10) are a missing version, another publisher and two servers that must meet, and none of those is made right by forcing.
- **One state directory for each package, across majors.** Rejected: an older major refuses state that a newer major has converted (section 9), so a user with both installed would be locked out of the older one as soon as the newer one ran. A directory for each major, and an import on the new major's first run, keeps both working.
- **A base system that needs packages.** Considered while Leander's library held trellis's modules: Leander would have been a package that the system could never remove. Making trellis a package with a dependency on Leander, and finding the display server by name, removes the case, and the rule that the base never needs a package keeps it removed.
- **A separate registry for each user, served by the user server.** It would work, but the user server would need `Exec`, and the rules of section 2 would be split between two servers.
- **`florist` installs directly, holding `Exec` under `sudo`.** Rejected: `florist` runs as the user and talks to the network, and `Exec` lets its holder install anything. `packages` holds it and checks every install itself, and `florist` is a client.
- **One index for every series and target** (as section 7 first had it). Replaced by #2087: nothing is taken out of an index, so one index for everything grows with every series, and every system would read every other series's releases to find its own.
- **Indexes that expire, as TUF's timestamp role does.** Rejected for `rose`: an expiring index has to be signed again before it expires, which needs a key that a machine can reach on a schedule, and `rose`'s key is offline. The sequence number stops an older index, and a longest age is a setting of the source, which `rose-nightly`, whose key is on a machine, uses.
- **Signing releases in CI, with the key in a GitHub secret.** Rejected (#2087): anything that can change a workflow, a third-party action in the job, or whoever takes over the repository's account could read the key, and a copied secret leaves no trace. The key signs what every Rose system installs for everyone, and taking it back needs every system's update boot. Releases are rare, and signing by hand is one step.
- **Trust the transport instead of signing.** Rejected: it would wait for TLS, and it trusts the server, not the package. A mirror, a cache or a file that a user downloaded is as good as the source when the package is signed.
- **The base looks for a well-known command name, such as `display`** (#2295). Rejected: the name would be the contract, with nothing to check that the command serves what the base needs, and any package could claim it, including a user's own.
- **The package describes what it changes.** Rejected: a package could understate it. The base defines the points, so it says what each one changes.
- **One provider of each point, and a second install refused.** Simpler, but changing from one display to another would be a removal and an install, with a text-only system between them. The administrator chooses instead, and the first installed is chosen until then.
- **Refusing to remove a provider while it runs.** Rejected: the base looks only at its points, so the running server goes on, and the base goes back to its own behaviour the next time that it looks.
- **A package's directory named with dashes, `library/language-leander-1`** (as section 9 first had it). Replaced by #2397: the library becomes one long flat list of every package's majors, and the name of a package can't be told from its major without parsing.
- **The major in the package's directory name, `library/language/leander-1`.** One level less, and each directory says what it is, but a group's directory then mixes packages and majors, `aragain-0.3`, `aragain-1`, `delve-0.1`, and no directory lists one package's majors.
- **The major as `major-1`, or `leander@1` as `florist` writes it.** `major-1` says what the directory is, and costs a longer path for something that its parent already explains. `@` is the notation for commands and `florist`, and isn't worth making a path's character.
- **Plural groups where there is a plural, `languages/leander`.** More accurate for a directory of peers, but `Rose.Core`, `UI.Html` and `Display` have none, so each new group would need a decision, and the groups without one are the most fundamental (section 9).
- **Packages by function in place of `Rose.Core`,** such as `System.Login` and `Time.Ntp`. Each command would have its own library and state, but the base system would no longer be one package, which the update boot and the rule that no package hides a base command (section 2) both lean on. A directory for each command in `Rose.Core`'s library gives most of the clarity (section 8).
- **A package format of Rose's own.** A zip archive is already served as a directory (ADR 0074), and any tool can make one.

## Open questions

- **Names.** `florist` for the command, as you get roses from a florist; `packages` for the server; `packages` for the category. Sources have names of their own, `rose` and `rose-nightly` (section 7).
- **Trusted keys for the user's own packages.** Is the system's list of keys a default that a user can only add to, or can a user remove the `rose` key for themselves?
- **Updating across a series.** A series update is a new install for now (0.4 to 0.5 was). When the 0.5 to 0.6 bridge (#1953) carries a system across, what happens to packages built for the old series: refused, kept as they are and marked old, or updated from their sources by the update boot?
- **An unmet dependency in a user's layer.** Should petal refuse to launch a command of a package whose dependency the system has taken away, rather than letting it fail when it reads its library?
- **Majors of the base system's libraries.** Raven's library is in the base system, not a package, and has no major in its path. If Raven became a package, `//library/language/raven` would become `language/raven/1`. Should a library role's path keep a name without the major for the newest one, so that such a move doesn't change every path that a user has written?
- **Each base command's own library and state** (#2397). `Rose.Core`'s library has a directory for each command (section 8), but a base command's `Package_Library` role still gives the whole package's library, and every base command shares one writable state, `home/package-state/rose/core`, so one base command can change another's state. Should petal bind a base command's package roles to its own directory, `rose/core/login`, as ADR 0060 would then say?
- **Importing state.** Is `Previous_Package_State` enough, or should a package be able to say that its new major's state format is unchanged, so that the new major uses the old directory's contents without a converter?
- **Trellis's package name.** Answered by #2295: `Display.Trellis`, which holds every program that only runs on the display (section 8). The screen driver and the console's display side are base system, and stay in it.

## Steps

1. The package format: the manifest, the signature, and a host tool `make-package` that builds an archive from a command's build and its library files, and checks it. The build makes Leander's archive, but still installs from the install list.
2. `packages` with the system layer only, and the install list's category `package`, so that init installs aragain from its archive, `Game.Aragain`, and the install list loses aragain's line (amended by #2079: aragain, not Leander, which moves to step 3). Login gives petal the lookup from `packages`. This is enough for ADR 0076's criterion 4.
3. Leander and trellis as packages, together (#2081): init installs Leander from its archive, and the install list loses Leander's lines; the display becomes the package `Display.Trellis`, with trellis's modules out of Leander's library and in its own, the console finds the display server as the provider of the `display` point (section 11; amended by #2295), a text-only install is one without the package, and `make check-install-list` refuses a base command that needs a package. The base system then needs no package, and never needed one between steps.
4. `Exec` retires a program by name; `florist install`, `update` and `remove` from a local archive, for the system, under `sudo packages`.
5. The user layer: the user server's bank for packages, exec's install into a bank, `home/packages`, and petal's binding of a user's library roles.
6. Sources, the signed index for each series and target, with its sequence number, the `rose` source on rose-os.org, which a release publishes to and the maintainer signs by hand, and the `rose-nightly` source, which every nightly build publishes to (amended by #2087). `make-package` checks a release against the previous one (section 9), and `florist` chooses versions by major (section 9). Idle writes a library role's major into the command's metadata, and petal binds `Previous_Package_State`. Withdrawn versions in the index, and holds. Each package's summary and keywords, in its manifest and in the index, the sources' pages, and `florist search` (amended by #2420-#2423; blancolioni/idle#193).
7. The update boot updates the system's packages from the media.
8. Leander's own repository builds its archive and publishes it, and the core pins a release of it.
