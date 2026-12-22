# 74. Zip archives as a file kind

- **Status:** Accepted
- **Date:** 2026-12-21
- **Amends:** [ADR 0047](0047-structured-files.md), sections 1 and open questions
- **Related:** #1932 (this decision), #524 (transient processes), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0003](0003-directories-files-and-users.md) (a process for each file and directory), [ADR 0009](0009-files-open-readers.md) (files open readers), [ADR 0012](0012-argument-modes-writable-interfaces-and-transactions.md) (rights are types), [ADR 0026](0026-commands-commit-their-own-versions.md) (versions), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0047](0047-structured-files.md) (structured files, which this amends), [ADR 0053](0053-file-and-directory-times.md) (file times), [ADR 0061](0061-observing-files-and-directories.md) (observing files and directories), idle#60 (operations fail by raising), [dcf-ada](https://github.com/blancolioni/dcf-ada) (the inflater)

## Context

A zip file is the usual way to bring a tree of files from somewhere else: source, documents, a game's data. Today the only way to use one on Rose would be to unpack it first, which needs a writable directory and room for a second copy.

Other systems let a user browse into a zip file as if it were a folder. The folder is a view in the file manager, not in the file system, so it falls apart as soon as anything else looks: an installer started from inside the archive can't find its own files, and it takes the user a long time to see why. The metaphor lies.

On Rose it can't be a view. Directory caps are indistinguishable, so whatever serves a zip file's tree *is* a directory to every client. Every operation that a directory or a file offers has to work, at the cost a client would expect, or the same lie comes back in a new form.

### What exists today

- **A file's kind is the interfaces its cap implements** (ADR 0047, section 1). Each kind has a command, which a directory launches in place of the file command for each file of the kind. The command takes the file command's arguments and gives its results, and keeps the bytes in the store that the file command uses. The records command does this for `Records.Sequence`.
- **Every kind keeps a bytes view** (ADR 0047, section 2). Copying and backup work on any file through `Files.File`.
- **A read-only directory is `Files.Kinded_Directory`** (ADR 0047, section 1, and ADR 0036, case 2): everything reached through it is read-only too, and `Entry_Kind` says what interface each entry's reader gets.
- **Every ordinary file is text** (ADR 0047, section 6). The file command serves `Text.Lines` beside `Files.File`, with `Timestamped` and a seekable reader. A file is a plain `Files.File` only where no file command serves it, such as in `isofs`.
- **A kind's interface descends from `Files.File`** (ADR 0047, section 1), and nothing yet descends from `Files.Directory` as well.
- **A file's kind is fixed when it is created,** and nothing converts an existing file to another kind (ADR 0047, open questions).
- **A kind is recorded in the directory entry,** so the only way to read a file as another kind would be to change its entry, which needs the right to write the directory. A zip file on a CD, in a directory given read-only, or inside another archive could never be read as a tree, though reading it changes nothing.
- **A directory keeps each file's `Replaceable`** (ADR 0047), and a kind's command reads the file command's state (ADR 0032), as the records command does.

### Constraints

- **Rights are types** (ADR 0012). What a holder can't do, its cap's type must say.
- **Nothing guesses a file's kind** from its name or its contents (ADR 0047).
- **New interfaces only.** `Files.File`, `Files.Directory` and `Common.Tree` don't change.

## Decision

### 1. A zip archive is a file kind that is also a directory

```ada
--  A file whose contents are a tree of files: its bytes, and the
--  read-only tree they hold.
interface Archives.Archive : Files.File, Files.Kinded_Directory is
end Archives.Archive;

--  The kind of a zip archive.
interface Archives.Zip_Archive : Archives.Archive is
end Archives.Zip_Archive;
```

- **`Archives.Zip_Archive` is the kind,** and names the format, so a directory's table of kinds launches the zip command for it. Another format, such as tar, is a kind of its own under `Archives.Archive`.
- **Programs ask for `Archives.Archive`,** or for `Files.Directory`, and don't care which format serves it.
- **One cap is both the bytes and the tree.** The parent directory hands the file out through `File_Cap` as a `Files.File`, as it does every kind. A program or petal that tests for `Files.Directory` finds the tree, so `cd` works into a zip file and `list` lists one, without either knowing about archives.
- **In its parent, the zip file is still a file.** `Entry_File_Kind` says `Ordinary_File` and `Entry_Kind` says `Archives.Zip_Archive`, so `kind` and `list` say what it is. The tree is reached only by asking the file for it.
- **ADR 0047, section 1, is amended:** a kind's interface descends from `Files.File`, and may descend from `Files.Directory` as well.

### 2. The zip command serves it

- **It is a kind's command,** as the records command is. It takes the file command's arguments and gives its results: the file's `Files.Writable_File` and its `Processes.Replaceable`. It keeps the bytes in the store it shares with the file command, keeps the file's times (ADR 0053), and can be replaced while it runs (ADR 0032).
- **Its `File_Cap` answers with `Archives.Zip_Archive`,** its most capable read-only interface.
- **One process serves the whole tree,** because the zip is one file (ADR 0003). Its entries aren't files of the parent directory and don't get processes of their own.
- **The inflater is dcf-ada,** a pure Ada library that reads stored and deflated entries, forked as `blancolioni/dcf-ada` for the changes that section 5 needs.
- **The zip viewer (section 9) shares its code.** The tree, the reader and the restart points are one library, which the kind's command gives the bytes it holds, and the viewer gives the bytes it reads from its source.

### 3. The tree is complete and read-only

- **The root and each subdirectory are `Files.Kinded_Directory`,** with `Timestamped`. A directory that the archive names only through the paths of the files under it exists all the same.
- **Each file in it is text,** as an ordinary file is: `Entry_Kind` gives `Text.Lines`'s id, and the file serves `Text.Lines`, `Files.File`, `Open_Seekable_Reader` and `Timestamped`, read-only.
- **Times** come from the entry's extended timestamp field when it has one, and from its DOS time otherwise. An entry with one time gives it as both created and modified.
- **No operation fails because the tree is in an archive.** A client is never given `Writable_Directory`, `Writable_File` or `Text.Writable_Lines`, so the only things it can't do are the ones its cap's type already says it can't.
- **An archive inside an archive is text,** since nothing guesses a kind. A view of it as `Archives.Zip_Archive` is a tree (section 9).

### 4. What it reads

- **Stored and deflated entries,** which are nearly all of the zip files in use.
- **ZIP64 is detected and refused, for now.** A ZIP64 archive's tree fails with a message that says so, as section 6's archives do; it is never read as if it weren't ZIP64. A writer that doesn't know an entry's size, such as Info-ZIP reading a pipe, marks even a small archive as ZIP64, so this matters before files over 4 GiB can exist on Rose. Reading it is #1944, which amends this section.
- **Names** in UTF-8 when the entry's language encoding flag is set, and in code page 437 otherwise, converted to UTF-8.
- **Each entry's CRC-32** is checked as it is read. A mismatch makes the read that reaches the end of the entry fail, and every later read.
- **An entry of another method,** such as bzip2 or LZMA, or an encrypted entry, is listed with its size and times, and opening it fails with a message that names the method. This is the one failure that isn't a type's. It is the same as a damaged file: the bytes are there but the server can't produce what they encode. Reading Deflate64, bzip2 and LZMA is #1945.

### 5. Reading costs the same anywhere in an entry

- **A seekable reader on a deflated entry keeps restart points:** the input bit position and the 32 KiB window, taken every 1 MiB of output. A seek resumes from the nearest point before it, so no seek inflates more than 1 MiB before it reaches its position.
- **Points are taken the first time an entry is read past them,** and kept while the process runs. They cost about 3% of the entry's size, and a seek to a point not yet taken inflates forward from the last one.
- **A stored entry needs none.** It seeks directly.

### 6. Bytes that aren't a zip

- **The bytes view still works,** so the file can be copied, replaced and backed up.
- **Every tree operation fails,** with a message that says why: no end of central directory, a damaged central directory, or names that can't be in a tree. The records command does the same with bytes that aren't a list (ADR 0047, section 5).
- **Names that can't be in a tree** fail the whole tree, not just the entry: an absolute name, a `..` component, an empty component, or two entries with the same name. Leaving an entry out would make the tree smaller than the archive, without saying so.

### 7. When the bytes change

- **The tree follows the committed bytes.** A commit that replaces the file's bytes (ADR 0026) is read as a new archive.
- **Caps opened on the old tree fail from then on:** directories, files and readers. A holder learns the tree changed instead of reading a mix of the old and the new.
- **Observers are told** once files and directories are observable (ADR 0061): a commit is one change to the file and to the root of its tree.

### 8. A file's recorded kind, and changing it

A file's kind, as its directory records it, is what the file *is*: which command serves it, and what its `File_Cap` gives. Changing it changes the directory, and needs the right to.

```ada
--  A kinded writable directory whose entries can change kind.
interface Files.Rekinding_Directory : Files.Kinded_Writable_Directory is
   procedure Change_Kind (Name : String; Kind : Endpoint);
   --  Serve the file Name as a file of Kind, from its present state.
end Files.Rekinding_Directory;
```

- **`Create_File_Of_Kind (Name, Archives.Zip_Archive)`** makes a new one, as for any kind.
- **`Change_Kind` changes an existing file's kind** in one call. The directory reads the file's state through the `Replaceable` it keeps, launches Kind's command from its table with that state, and replaces the entry's caps and recorded kind together. The old process then ends. Bytes, times and anything else in the state come across, no bytes pass through a client, and there is no moment when the name is missing.
- **It fails, changing nothing,** if Name isn't an ordinary file, Kind isn't in the table, or Kind's command can't read the state, as a failed replacement leaves the old version running (ADR 0032, section 7).
- **Caps to the old file fail from then on,** as when an archive's bytes are replaced (section 7).
- **It isn't ADR 0032's handover.** That moves the process's identity, so old caps would keep working, but it needs mem's `Replace_Process`, which ADR 0032 keeps for updates. A new process from the old one's state needs no new right.
- **A new interface,** since `Files.Kinded_Writable_Directory` was released in 0.5.0. `Files.Full_Directory` descends from it as well.
- **A `retype NAME KIND` command calls it,** given its directory as `in out`, with the kind named as `kind` writes it.
- **This answers ADR 0047's open question** about changing a file's kind.

### 9. Views: reading a file as a kind

A view reads a file's bytes as a kind, without changing the file or its directory. It needs only the bytes, so anyone who can read a file can view it as any kind there is a viewer for: a zip file on a CD, in a directory given read-only, or inside another archive.

```ada
--  A table of kinds that can also give a kind's viewer.
interface Files.Viewing_Kind_Table : Files.Kind_Table is
   function View_For (Kind : Endpoint) return interface Processes.Launch;
   --  The launch interface of the command that views a file as Kind.
   --  Fails for a kind that has no viewer.
end Files.Viewing_Kind_Table;
```

- **A kind's viewer is a command** that takes `Source : in Files.File` and gives the kind's read-only interface as its first result: the zip viewer gives `Archives.Zip_Archive`. Its only role is `Caps.Create_Endpoint`, so that an asker can launch the viewer of any kind in the same way.
- **A view is the whole of the kind,** not a lesser form. The zip viewer's tree is section 3's, with section 4's reading and section 5's seeks.
- **It is asked for, never guessed.** Petal makes a view only when the user names the kind, and a program only when it names one. Nothing makes a view from a file's name or contents.
- **The asker pays.** The viewer runs in a bank of the asker's, which it launches the viewer against, and is transient (#524): a checkpoint doesn't save it. The asker ends the view by destroying that bank. A view's caps can be copied, so their release can't end it. The viewer opens a reader on the source for each read and releases it at once, so it holds nothing of the source's when its bank goes.
- **When the source changes,** a view's caps fail, as section 7 says for the recorded kind. Until files are observable (ADR 0061), the viewer compares the source's `Modified` time and size before each tree operation, and then it observes the source.
- **The kinds command serves the table,** with `Add_Viewer (Kind, Launch)` on its registry, `Files.Viewing_Kind_Registry`, which descends from `Files.Kind_Registry` and the viewing table. Petal is given the table as `Files.Viewing_Kind_Table`, through the role `Files.Viewing_Kinds`: init gives it to the supervisor, which passes it to petal at the console and, through `Screens.Session_Console.Set_Viewing`, to the petal of each window. The directories' table is unchanged.
- **Petal's form for a view is a segment's parameter,** `NAME;KIND` (RFC 3986, section 3.3): `cd //library/x.zip;Archives.Zip_Archive/docs`. The kind is read without regard to case, and petal writes it as `kind` does, so `pwd` gives a path that petal reads back as the same view. Only a kind that is a directory can be viewed in a path. At the end of a path the view is a file as well, the file that the viewer gave, so it can be read and copied; a copy takes the file's name, without the kind. A name can't contain `;`. Petal launches the viewer in a bank below its own: a view on the current directory's path lasts until the current directory leaves it, and a view in a command's arguments until the command ends, so a background job can't be given one.
- **Viewing doesn't replace recording.** A directory still gives a file's recorded kind through `File_Cap`, so a program that opens a file by name (ADR 0045) gets it without asking for a view.

### 10. Not in this decision

- **Writing zip files.** A writable tree would be a different interface, and would need versions of its own.
- **Other formats,** each of which would be a kind under `Archives.Archive`.
- **`isofs`,** whose files are plain `Files.File` without `Text.Lines`. It has the gap this ADR closes for archives, and is a separate issue.
- **Recording a Rose kind in an entry,** in an extra field, for archives that Rose writes.

## Consequences

- **A zip file is a directory in every client's eyes,** through one cap, with nothing for a program to learn.
- **Every kind's command can now serve a tree** as well as its bytes, which other containers can use.
- **The directory, file and text interfaces don't change.** `Archives.Archive` and `Archives.Zip_Archive` are new.
- **The kinds table gains an entry and a viewer,** and `retype` is a new command.
- **A file's kind is two things:** what its directory records, which needs the right to write the directory to change, and the views anyone who can read it may make. Reading a file as a kind is never refused for lack of a right to write.
- **ADR 0047 is amended:** a kind's interface may descend from `Files.Directory` (section 1), a recorded kind can be changed (section 8), and a file can be viewed as a kind (section 9).
- **A shared test of `Directory`, `File` and `Text.Lines`,** run unchanged against the directory command and against a zip file, is what holds this decision to its promise.
- **Each process that serves a large archive holds restart points** for the entries read in it, which a checkpoint saves.

## Alternatives considered

- **A command that takes a zip file and gives a directory.** It is honest, since the user asks for the tree, but the zip file isn't a directory and the tree has no name. Every program that wanted one would need the command, and a petal binding for the result.
- **Unpacking to disk.** Needs a writable directory and room for a copy, and the copy isn't the archive: replacing the zip file doesn't change it.
- **Petal or a directory treating `*.zip` as a directory.** It guesses the kind from a name, which ADR 0047 rules out, and is the browse-only view that other systems have.
- **A process for each entry,** as a directory has for each file. Thousands of processes for a large archive, each needing the inflater and the archive's bytes.
- **A plain `Files.Directory`,** without kinds or `Text.Lines`. Cheaper, but a program that asks for `Text.Lines` would fail on a file in an archive and work on the same file outside it.
- **Inflating every entry at open,** in place of restart points. Simple, but an archive's open would cost its whole uncompressed size in memory.
- **Restarting a deflated entry from its start on a backward seek.** A seek would cost more the further into the entry it went, which is a failure in practice, not in the type.
- **A `retype` command made of directory operations:** create an entry of the kind under another name, copy the bytes, commit, delete the old entry and rename. `Rename` refuses an existing name, so the name would be missing between the delete and the rename, a failure there would leave the other entry behind, and the file's times would be lost.
- **Changing a kind by ADR 0032's handover,** which would keep old caps working. It needs mem's `Replace_Process`, which nothing in a running system is given.
- **Recorded kinds only, with no views.** Reading a file as a kind would need the right to write its directory, so a zip file on a CD or inside another archive could never be a tree.
- **Views only, with no recorded kinds.** ADR 0047 rejects this: a program that opens a file by name would get only bytes.
- **Keeping the old tree for caps opened before a commit.** The process would hold two archives, and a holder would read a file that no longer exists.
- **zlib through gnatcoll-bindings,** or Zip-Ada. zlib is C, which Rose can't run yet (#1888). Zip-Ada reads more methods, but is larger and uses more of the run-time system than the two methods need.

## Open questions

- **The restart interval.** 1 MiB bounds a seek at about the time it takes to inflate 1 MiB; the measurement in the implementation sets the real interval.
- **The `retype` name.**
- **Naming a kind:** `retype` and petal take a kind by its interface's name, as `kind` writes it, and need the name's endpoint id. The kinds table could keep names with its kinds, or each program could know the names it was built with.

## Implementation

1. dcf-ada as a submodule (`src/library/dcf`), built with the userland run-time system, with a test that inflates sample archives.
2. The zip library: central directory, ZIP64, names, checks of section 6, CRC-32, restart points, and the tree.
3. `Archives.Archive` and `Archives.Zip_Archive`, the zip kind's command, and its entry in the kinds table.
4. `Files.Viewing_Kind_Table`, the zip viewer, and petal's form for a view.
5. A shared test of `Directory`, `File` and `Text.Lines`, run against the directory command, a zip file and a view of one, with seeks backwards and forwards through a large deflated entry and a bound on each seek.
6. `Files.Rekinding_Directory`, `retype`, and a section in the book.
