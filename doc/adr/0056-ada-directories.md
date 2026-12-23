# 56. Ada.Directories in the userland run-time system

- **Status:** Accepted
- **Date:** 2026-12-04
- **Related:** #1331 (this decision), #1124 and [ADR 0045](0045-opening-files-by-name.md) (opening files by name), #1334 and [ADR 0053](0053-file-and-directory-times.md) (file times), #1332 (HAC), [ADR 0002](0002-typed-commands-and-directory-caps.md) (directory caps), [ADR 0012](0012-argument-modes-writable-interfaces-and-transactions.md) (rights are types), [ADR 0026](0026-commands-commit-their-own-versions.md) (commands commit their own versions), [ADR 0027](0027-new-files-in-a-transaction.md) (new files in a transaction), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0044](0044-petal-paths-as-uri-references.md) (paths as URI references)
- **Amends:** [ADR 0045](0045-opening-files-by-name.md), section 4, which says that the current directory has no name

## Context

ADR 0045 lets `Ada.Text_IO` open and create files by name. It resolves a name with ADR 0044's rules, from the current directory that the command declares as a role, or from a table of named directories, and it left `Ada.Directories` as separate work.

`Ada.Directories` is the rest of what a program written for an Ada with files expects: whether a name exists, what kind of file it is, its size and time, searching a directory, and creating, deleting, renaming and copying. Without it, a ported program has every use patched out, and some can't be: HAC renames fifteen of its subprograms and six of its types in the spec of `HAT`, the package that its interpreted programs see (#1332).

Most of `Ada.Directories` maps directly onto `Files.Directory` and its views (ADR 0036). Four parts don't, and need a decision:

- **Full names.** `Full_Name` and `Current_Directory` return a name that means the same file wherever the program's default directory is. Rose has no root to write such a name from. ADR 0045 refuses `/path`, and its section 4 says that the current directory isn't in the table of names, so nothing names the directory that the command was granted.
- **Changing the default directory.** `Set_Directory` changes what relative names start from. ADR 0045 has one current directory, fixed at launch.
- **`Rename` between directories.** `Files.Writable_Directory.Rename` renames an entry within one directory.
- **`Delete_Tree`,** which is many deletes, with no transaction over them.

## Decision

### 1. The granted directory is named `//.`

The run-time system calls the current directory that the command was granted `//.`. Its table of names (ADR 0045, section 4) holds it under the name `.`, which petal's table never uses, since in a path `.` already means the current directory.

- **`Full_Name` and `Current_Directory` return `//.` names** for anything under the granted directory: `Full_Name ("docs/notes")` is `//./docs/notes`. Anything reached through another name keeps that name: `//system/version`.
- **A `//.` name holds the rights the command was granted.** It resolves through the cap that the run-time system holds for the role, so `Full_Name` of a file in a writable current directory can be opened for writing. A `//name` name from `Files.Named_Directories` is read-only, as ADR 0045, section 3, says.
- **The name means something only inside the program.** Another program's `//.` is its own granted directory. A program that writes a `Full_Name` into a file for later, or prints one for a person, should know that. Petal doesn't accept `//.`.
- **The rest of ADR 0045 is unchanged.** `/path` is still refused, and `..` still can't climb above `//.` or above a named directory.

This amends ADR 0045, section 4.

### 2. The default directory moves within what was granted

- **The default directory starts as `//.`.** Relative names, in `Ada.Text_IO` as in `Ada.Directories`, start from the default directory, not from `//.`.
- **`Set_Directory` takes any name that reaches a directory,** relative or full, `//system` included. `Current_Directory` returns its full name.
- **`..` is resolved against the default directory's full name,** and is refused where it would climb above `//.` or above a table name. So after `Set_Directory ("docs")`, `..` is `//.`, and `../..` raises `Name_Error`.
- **The rights follow the name.** A default directory under `//.` has the granted view; one under `//system` is read-only.

### 3. What each operation needs and does

Rights are tested by the type of the cap that the run-time system holds, with a membership test (ADR 0045, section 5). A missing right raises `Use_Error`. A name that breaks ADR 0044's or section 1's rules raises `Name_Error`.

| Operation | Needs | Does |
|---|---|---|
| `Exists` | any view | resolves the name; `False` if any step is missing, an unknown table name included |
| `Kind`, `Size` | any view | `Entry_File_Kind`, `Entry_Size` in the containing directory. `Size` of a directory or a special file raises `Use_Error`. |
| `Modification_Time` | any view | `Entry_Modified` (ADR 0053). A time of 0, from a file served without a clock, raises `Use_Error`. |
| `Start_Search`, `Get_Next_Entry`, `Search` | any view | reads the directory's entries once, at the start (section 4) |
| `Current_Directory`, `Set_Directory` | any view | section 2 |
| `Create_Directory` | `Writable_Directory` | `Create_Directory` in the containing directory |
| `Create_Path` | `Writable_Directory` where a step is missing | `Create_Directory` for each missing step, in order |
| `Delete_File` | `Writable_Directory` | `Delete_File`, for an ordinary or a special file |
| `Delete_Directory` | `Writable_Directory` | `Delete_Directory`, which fails if it has entries |
| `Delete_Tree` | `Writable_Directory` | section 6 |
| `Rename` | `Writable_Directory` | section 5 |
| `Copy_File` | read the source; `Fixed_Directory` to replace a target, `Writable_Directory` to create one | `Open_Reader`; `Get_Writable_File` or `Create_File`; `New_Version`, `Rewrite`, copy, commit |
| `Simple_Name`, `Containing_Directory`, `Extension`, `Base_Name`, `Compose`, `Ada.Directories.Hierarchical_File_Names` | nothing | name arithmetic, section 7 |
| `Name_Case_Equivalence` | nothing | `Case_Sensitive`, since every tree matches names exactly (ADR 0042, section 1) |

- **Each change is one directory operation,** and so one transaction of that directory's server, except `Create_Path`, `Delete_Tree` and `Copy_File`, which are several.
- **`Copy_File` commits once,** when the copy is complete, as `Text_IO`'s `Close` does (ADR 0045, section 5). If the copy fails, the target is left as it was. A new target is created first with `Create_File`, so a failed copy can leave it empty, as ADR 0045 says for `Create` (ADR 0027).
- **`Form` strings are ignored,** as in ADR 0045.

### 4. Searching

- **`Start_Search` reads the directory once:** each entry's name, kind, size and modification time. `Files.Directory`'s indexes are only valid while the directory doesn't change, and a search can last as long as the program likes. A search sees the directory as it was when it started, and `More_Entries` doesn't change as the directory does.
- **Size and time are read for the entries that pass the filter and the pattern,** not for all of them, since each is a call to the entry's process.
- **`Pattern`** is a glob, as GNAT's is: `*`, `?` and `[...]`. The empty pattern matches every name. The run-time system takes `System.Regexp` from GNAT unchanged.
- **`Special_File` is the filter for a special file,** an entry that `Files.Directory` calls one.
- **A directory has no `.` or `..` entries,** so a search doesn't return them, unless an entry was made with that name (section 7).

### 5. Rename within one directory

- **`Rename (Old_Name, New_Name)` works when both names are in the same directory,** after resolving: `Rename ("a/x", "a/y")`, or `Rename ("x", "//./x2")` when the default directory is `//.`. It is `Files.Writable_Directory.Rename`, so caps held to the file or directory keep working.
- **Between two directories it raises `Use_Error`.** The two are compared by their full names, since a cap can't say which directory it is.
- **Moving an entry needs a new operation on `Files.Writable_Directory`**, one that takes the other directory's cap and hands over the entry's process, bank and caps. That's an interface change, for a later issue. A copy and a delete would be a different file, with new times and caps, so the run-time system doesn't do one quietly.

### 6. Delete_Tree isn't atomic

- **`Delete_Tree` deletes depth first:** each directory's files, then its directories, then itself.
- **If a delete fails part way, what was already deleted stays deleted,** and the exception is raised from where it failed. A read-only or protected entry, or a missing right, stops it there.
- **An atomic delete needs a transaction over a directory tree,** which Rose doesn't have (#634 is versions of one directory). When it does, `Delete_Tree` can use it without changing what the program sees, except that a failure leaves nothing deleted.

### 7. Names

- **Full names begin with `//`:** `Is_Full_Name` and `Is_Relative_Name` say whether a name does. `Is_Root_Directory_Name` is true for `//name` alone, `//.` included, and `Initial_Directory` of a full name is its `//name`.
- **`Containing_Directory` of a root,** `//name`, raises `Use_Error`, since a directory cap has no parent. Of a simple name, it is the default directory's full name.
- **`Compose` and the other name functions** work on the text only, with ADR 0044's rules: `/` separates segments, and an empty segment is refused. They never look the name up.
- **`.` and `..` as segments** are resolved when a name is used, by section 2's rules. `Is_Current_Directory_Name` and `Is_Parent_Directory_Name` recognise them. A directory refuses only empty and too-long names today, so an entry called `.` or `..` can exist, made through the interface. No name reaches it, as none does in petal, and a search returns it like any other entry.

### 8. Not in scope

- **`Ada.Directories.Information`,** GNAT's implementation-defined child, has nothing Rose's directories can answer that isn't already here.
- **`Ada.Environment_Variables`.** Rose has no environment.
- **Setting times.** ADR 0053 has no operation that sets a time, so nothing here sets one.

## Consequences

- **A program written for an Ada with files can be built for Rose** without patching out `Ada.Directories`, and HAC's `HAT` can be ported unchanged (#1332).
- **Authority is still what the IDL shows.** `Ada.Directories` reaches nothing that `Ada.Text_IO` doesn't: the current-directory role the command declares, and read-only named directories.
- **Full names are local to the program.** `//.` means the granted directory, and a program can't give another program a name for it. That suits a program working on its own files, and it's the price of having no global names.
- **`Rename` across directories and `Delete_Tree`'s atomicity are left for interface work,** each with a defined behaviour until then: `Use_Error`, and deletes that stay done.
- **The run-time system gains `System.Regexp`,** unchanged from GNAT.

## Alternatives considered

- **Petal tells the run-time system the name of the directory it granted,** such as `//home/docs`, and `Full_Name` uses it. Names would look like `pwd`'s, and petal would accept them. But a command launched by something other than petal has no such name, so the run-time system needs a name of its own anyway; the role would need a second, string-valued part, which no role has; and a name that petal also resolves would reach the directory through `Named_Directories`, read-only, unless the run-time system recognised its own prefix. `//.` is simpler, and petal's name can be added later as an alias.
- **`Full_Name` returns a path relative to the granted directory,** without a prefix. That's indistinguishable from a relative name, which `Set_Directory` would then resolve differently.
- **No `Set_Directory`:** the default directory is always the granted one. Ported programs use `Set_Directory`, and HAC's `HAT` renames it.
- **`Rename` across directories as a copy and a delete.** It makes a new file with new times, and the caps held to the old one stop working. A program asking to rename doesn't expect that.
- **`Delete_Tree` that first checks every entry can be deleted.** That narrows the window but doesn't close it, since the tree can change between the check and the deletes.
- **Stubs that raise `Use_Error`** for everything but name arithmetic. The user chose full support (#1331).

## Implementation

1. `Ada.Directories` and `Ada.Directories.Hierarchical_File_Names`: GNAT's specs (`a-direct.ads`, `a-dhfina.ads`), with Rose's bodies in `rts/user/src/adainclude`, over ADR 0045's resolver and table of names. The table gains `.`, and the resolver the default directory.
2. `System.Regexp` added to `rts/user/gnat-units`.
3. A self test that creates a path, searches it with a pattern and a filter, checks kinds, sizes and times, renames, copies and deletes a tree under a writable current directory, and one that checks `Use_Error` for each change under a read-only one.
4. The Rose Book: `programs.adoc`, which lists `Ada.Directories` as missing, and `files.adoc` on `//.`.
