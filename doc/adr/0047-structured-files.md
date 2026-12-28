# 47. Structured files: a server for each kind

- **Status:** Accepted
- **Date:** 2026-11-26, amended 2026-11-29 and 2026-11-30
- **Amended by:** [ADR 0074](0074-zip-archives-as-a-file-kind.md): a kind may also be a directory, a recorded kind can be changed, and a file can be viewed as a kind
- **Related:** #1147 (this decision), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed streams, IDL record types), [ADR 0003](0003-directories-files-and-users.md) (a process for each file and directory), [ADR 0009](0009-files-open-readers.md) (files open readers), [ADR 0012](0012-argument-modes-writable-interfaces-and-transactions.md) (rights are types, `or` lists), [ADR 0026](0026-commands-commit-their-own-versions.md) (commands commit their own versions), [ADR 0042](0042-configuration-as-a-tree.md) (configuration as a tree), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0048](0048-records-and-views.md) (records, views and lists), #140 (core stream interfaces and unit types), #731 (configuration server), #732 (`Rose.Configuration` library), #1155, #1156, #1157 (the follow-up work), #1226 (`Rose.Lists`), idle#113 (record types)

## Context

Files aren't all alike. Most are plain text. Some are arrays of one record type, such as a log of events or a table of scores. Some are configuration, with keys, values and child keys. Some are databases, with many writers, queries, and commits while they stay open.

On Unix every file is bytes. A program learns what the bytes mean from the file's name or its first few bytes, and brings its own parser. Two programs reading the same format can disagree about it, and nothing checks that a file is the kind its reader expects.

Rose already avoids this in two places. A program finds out what it was given from the interfaces its cap implements, not by asking (ADR 0012, section 6). A configuration is a `Tree` whose leaves are single values, not a file in a format (ADR 0042).

### What exists today

- **`Files.File`** has `Size`, `Open_Reader` (from `Streams.Readable`) and `Open_Seekable_Reader`. A file is bytes, and opens readers (ADR 0009).
- **Each file is a process.** A directory launches the file command, `Rose.Core.File`, for each file it creates, in a bank of the file's own, and the file's contents are on that process's heap (ADR 0003, #760).
- **`Files.Directory`** is a `Common.Tree`. Its entries are directories, ordinary files and special files, and the directory records which with each entry, as a `File_Kind`, to choose the command it launches.
- **A configuration leaf is one value as text** (ADR 0042, section 3). `Rose.Configuration` (#732) will parse it, with one spelling for each type: `true` and `false`, decimal integers, `#rrggbb` colours.
- **The IDL has record types** (idle#113), with views and field tables (ADR 0048).
- **A list of records describes itself.** It starts with a header that gives its record's type id and a table of its fields (ADR 0048, section 7), and `Rose.Lists` reads and writes it (#1226). `sort` reads one from a file.
- **`Ada.Text_IO` can open files by name** (ADR 0045). `Sequential_IO` and `Direct_IO` aren't in the run-time system.

## Decision

### 1. A file's kind is the interfaces its cap implements

- **Each kind has a server**, which implements an interface descending from `Files.File`: `Text.Lines` for text, `Records.Sequence` for records, and so on. `Files.File` is one interface among several, and is the least of them.
- **A program asks for the kind it needs** in its signature, with ADR 0012's `or` lists, such as `Input : in Files.File or Text.Lines`. Petal passes the most capable form it holds, and the program tests for it with a membership test.
- **Nothing guesses a file's kind** from its name or its contents. The kind is recorded with the directory entry when the file is created.
- **A kind is named by its interface,** by the endpoint id that idle gives the interface, such as `Records.Sequence`'s. A program names a kind as it asks for one in its signature, by what the file does and not by the program that serves it, and a kind that doesn't exist is a constant that doesn't compile.
- **A kind is served by a command of its own.** A directory already launches a process for each file. For a file of a kind, it launches that kind's command in place of the file command, and the process keeps the file's bytes itself, as the file command does.
- **The directory is given a table of kinds,** `Files.Kind_Table`, as its `Kinds` argument: `Launch_For (Kind)` gives the launch interface of the command that serves a kind, and fails for one the table doesn't have. A directory hands its table to the directories it creates, and one without a table makes only ordinary files. Which command serves a kind can change without changing a program that creates or reads one, or the directory.
- **The `kinds` command serves a table,** as `Files.Kind_Registry`, which adds `Add_Kind (Kind, Launch)`. Its launcher adds the kinds, and gives directories the table alone, as the registry's `Kind_Table` ancestor. A table served in the process that creates files of its kinds would deadlock: the directory calls the table while the creator waits on the directory.
- **Each kind's command takes the file command's arguments and gives its results,** in the same order, so the directory launches and calls every kind as it does the file command: it is given the cap set service, and gives back the file's `Writable_File` and its `Replaceable`. An IDL role can't say this, since a role has no results, so `Files.Kind_Table`'s package says it.
- **`Create_File` is unchanged** and makes an ordinary file. `Files.Kinded_Writable_Directory`, a descendant of `Files.Writable_Directory`, adds `Create_File_Of_Kind (Name, Kind)`, which finds `Kind` in the table and refuses one that isn't there, making no entry. `Files.File`'s and `Text.Lines`'s ids make an ordinary file. `Files.Directory` and its `File_Kind` don't change.
- **Readers learn a file's kind too.** `Files.Kinded_Directory`, a descendant of `Files.Directory`, adds `Entry_Kind (Index)`: the interface that a reader of the file gets, which for an ordinary file is `Text.Lines`'s id (section 6). `Files.Kinded_Writable_Directory` descends from it as well.
- **Kinds sit beside the directory's rights, not above them.** The directory command's object is `Files.Full_Directory`, which descends from `Files.Protecting_Directory` and `Files.Kinded_Writable_Directory` and declares nothing. Its `Directory_Cap` gives `Kinded_Directory`, and its `Writable_Directory_Cap` gives `Kinded_Writable_Directory`; the rights to link and to protect stay with those who were given them. (Amended by #2397: a directory's maker gets its `Full_Directory`, with every right; ADR 0036, section 9.) A holder of any form reaches `Entry_Kind` by asking for the `Directory` ancestor, since a server answers that from the object (idle#158).
- **A directory treats every file alike.** It records each entry's kind, and keeps the kind's caps as it keeps a file's, but never calls a kind's interface. A new kind needs a new command and an entry in the table, and no change to the directory.
- **Readers are given the kind's interface** through `File_Cap`. A kind's command answers `File_Cap` with the cap of its most capable read-only interface, such as `Records.Sequence`, which descends from `Files.File`. The directory hands it out as a `Files.File`, as it does today, and the reader, or petal for an `or` list, opens the kind's client on it.

### 2. Every kind keeps a bytes view

- **Every kind answers `Files.File`,** with a canonical serialisation of its contents. Copying, backup, export and the host target (#1101) work on any file through this view, without knowing its kind.
- **For text, records and configuration, the bytes are how the file is stored.** The kind server keeps no other copy, so the bytes always match the structure, and writing the bytes back gives the same file.
- **For a database, the bytes are an export** (section 8), which the database server can import.
- **The canonical form is the kind server's to define,** and is written in the kind's interface package.

### 3. Values are ADR 0048's field kinds

- **The values in structured files are the kinds of ADR 0048's field table** (section 7): unsigned and signed words and double words, `Boolean`, enumerations, strings (UTF-8), and records. Record files and configuration leaves share them.
- **Units** come with the word kinds, as ADR 0048 gives them (idle#118).
- **No floats** until a field needs one. One is then a new field kind, in ADR 0048's table and here.
- **The text spelling of each is ADR 0042's** (#732), so a value reads the same in a configuration leaf and in a typed stream's text rendering (idle#118).
- **No caps.** A value is data. A cap in a configuration is a cap entry of the configuration server (ADR 0042, section 4), not a value.

### 4. A record file is a list

- **A record file's bytes are a list** (ADR 0048, section 7): the header, with the record's type id and its field table, then the records. A program can read any record file without the IDL that defined it, and a list written to a file is a record file.
- **Its record may have record fields** (ADR 0048, section 6). `Records.Sequence` (section 5) names a field within one by a dotted path, as a view does.
- **Records change by gaining fields with defaults** (ADR 0048, section 4). A reader finds the fields it knows by name in the file's table, and gives a field the file lacks its default.

### 5. Record files

- **`Records.Sequence`** gives `Type_Id`, `Row_Count`, `Field_Count`, `Field_Name`, `Field_Kind`, a getter for each value kind, such as `Get_Unsigned (Row, Field)`, and `Read_Row`, a row's encoding. Its fields are the record's values: a field that is a record isn't one, and its own fields are, named by a dotted path.
- **Rows are changed through a version,** as lines are. `Records.Writable_Sequence` is what the records command serves, and its version, `Records.Sequence_Version`, adds `Append_Row`, `Set_Row` and `Delete_Row`, each given a row's whole encoding. The version is `Common.Transactional`, so a command commits it (ADR 0026).
- **An empty record file is an empty list,** of no record, whose `Type_Id` is 0, and it refuses a row. Whoever creates a record file writes the list's header first, through `Rewrite`, as `Rose.Lists.Typed`'s writer does.
- **The records command serves it,** and finds each row from the records' lengths the first time a row is asked for after the file changes. It shares the file command's store of bytes, readers and writers, so its state is the file command's. A record file whose bytes aren't a list still has its bytes view, and its record operations fail.
- **`>` makes a record file** for a command that writes records (#1317): one whose standard output stream carries a record, or whose output argument carries a record or its type parameter. Petal creates the file with `Create_File_Of_Kind (Name, Records.Sequence)`, and an ordinary file if the directory can't, and the list is written through the version's `Rewrite` as before. A file's kind is fixed when its name is created: `>` replaces what an existing file holds, and never swaps the entry, so records can go in an ordinary file, but text can't go in a record file, which petal refuses at the prompt. The `kind` command writes an entry's kind, and `rows` writes a field of each row of a record file.
- **`Append` to a record file appends a list** (#1755). The records command's writers from `Append`, of the file or of its version, hold what they are given until they have the whole of the list header that it starts with. If it is the file's header, byte for byte, type id and field table, they write only the records after it, so the bytes stay one list; if the file is empty, or its bytes aren't a list, they write all they are given (section 2). Another header, or bytes that aren't a list, are refused: the write fails, nothing of it is written, and so does every write after it. `Rewrite` and `Append_Row` are unchanged. A writer keeps what it holds of a header across a replacement (`File_Store`'s state, format 3). So `>>` adds records to a record file of the same record. Petal refuses other records at the prompt when it knows their type id, from the command's metadata or the list file or stage that a generic command reads, and otherwise the command's write fails. `>>` of records into an ordinary file that isn't empty is refused, where they would follow text or make a second list.
- **Reading in order needs no server.** `Rose.Lists.Typed` reads any file's bytes as a list of one record, and refuses a list of another (#1226). `Rose.Lists.Any` reads any record by its table.
- **Typed access by row is an Ada generic** over `Records.Sequence`, like `Ada.Direct_IO`, instantiated with the type id, field table and codec that idle generates for a record. Opening a file through it compares the file's type id with the record's, and raises on a mismatch. Unlike `Direct_IO`, it never reads a file as a type it wasn't written as.

### 6. Text

- **`Text.Lines`** gives `Line_Count` and `Get_Line (Index) return String`. Text is UTF-8, as configuration leaves are (ADR 0042, section 3).
- **A writable descendant** replaces, inserts and deletes lines, and is `Common.Transactional`.
- **An ordinary file is text unless it was created as something else.** The file command serves `Text.Lines` over the bytes it holds, so every ordinary file is text, and text needs no kind of its own. A file is a plain `Files.File` only where no file command serves it, such as in `isofs`.

### 7. Configuration leaves can be typed

- **ADR 0042 holds:** a configuration is a `Tree`, and a leaf is one value, stored as its text spelling.
- **`Values.Value`,** a descendant of `Streams.Readable`, adds `Value_Kind` and a getter for each kind. The configuration server (#731) serves its leaves as `Values.Value`.
- **The library tests for it.** `Rose.Configuration` (#732) uses a leaf's `Values.Value` getters when the leaf implements it, and otherwise parses the leaf's text. A directory of one-line files stays a valid configuration.

### 8. Databases are objects, not files

- **A database is a persistent process** that keeps its data in memory and is checkpointed with everything else. It needs no file format of its own.
- **It is `Common.Transactional`,** committing while it stays open, which `Close` in ADR 0045 can't do.
- **A directory can name one,** as an entry that isn't an ordinary file, as a special file is named today (ADR 0035).
- **Its bytes view is an export,** for backup and moving between systems (section 2).
- **Its query interface waits for a program that needs one.**

### 9. Order

1. Value kinds, and `Values.Value` for configuration leaves (sections 3 and 7), with #731 and #732.
2. Text (section 6), in the file command (#1156).
3. Kinds in directories (section 1, #1155), then records (sections 4 and 5, #1157).
4. Databases (section 8), when a program needs one.

## Consequences

- **A program can't misread a file's kind.** It asks for an interface, and gets it or doesn't.
- **Every file can still be copied and backed up** without knowing its kind, through its bytes view.
- **One process for each file stays the rule.** A kind changes which command a directory launches, and a file of a kind is handed over (ADR 0032) and deleted with its bank as any file is.
- **Lists and record files are one format.** A list that a command writes to a file can be served as records, and a record file can be read as a list.
- **Every ordinary file is text** once the file command serves `Text.Lines`.
- **Directories record a kind for each entry,** in their state, and hold a table of kinds, an interface id and a launch cap for each. A file copied in from outside, such as from `isofs` or the host, arrives as text or plain bytes, and is given a kind when it is created as one.
- **New interfaces only,** which fits the interface rules from 0.4.1. `Files.File`, `Files.Directory` and `Common.Tree` don't change.
- **`Sequential_IO` and `Direct_IO`** can be added to the run-time system over `Rose.Lists` and `Records.Sequence`, with the same check at open, after ADR 0045's `Text_IO`.
- **ADR 0048 section 6 is amended:** a record file is a list, so its record may have record fields.

## Alternatives considered

- **A format in the bytes, and a parser in each program,** as on Unix. Every reader would carry its own parser, and a file's kind would be a guess.
- **One store that knows every layout.** One server would grow with every kind, and a new kind would mean changing it.
- **A type system in the IDL** for files, with variants and arrays. Every file would need its IDL to be read, and the IDL compiler would grow for a need that ADR 0048's records meet.
- **Files typed only by the program,** as `Ada.Direct_IO` is, with no description in the file. Nothing would catch a file read as the wrong type, and a file would be unreadable without the program that wrote it.
- **No bytes view for structured kinds.** Copying, backup and export would each need to know every kind.
- **Petal wraps a file in its kind's view** when it binds an argument, rather than the directory. Programs that open files by name (ADR 0045) would get only bytes, and the kind would have to be recorded somewhere other than the entry anyway.
- **A kind server that wraps the file command's process,** given its bytes file, as this ADR first had it. Two processes for each file of a kind, and the bytes would cross between them on every change.
- **A record file format of its own,** flat, beside ADR 0048's lists. Two headers that say the same thing, and a list in a file couldn't be served as records.
- **A text command, beside the file command.** Every file would be one or the other, and nothing needs text stored as anything but its bytes.
- **A new `File_Kind` literal for each kind.** It changes `Files.Directory`, and a reader built before a kind was added would meet a literal it doesn't know.
- **A kind named by its command,** such as `Rose.Core.Records`, as a string. The creator would name a program where it wants an interface, and a misspelt kind would be found only when the call is made.
- **The creator passes the kind command's launch cap.** A directory is given only the launch caps of the commands it serves, so that it can create nothing else, and this would run any program the caller chose in the directory's banks.

## Open questions

- **Large values,** such as an image in a configuration leaf. ADR 0042 reads them through `Get_Reader`, and they may need a value kind of their own.
- **Colours,** which ADR 0042 spells `#rrggbb`: answered by #732. A colour is a spelling of `Rose.Configuration`'s, `#rrggbb` in either case, read as an unsigned 24-bit value. It isn't a value kind of its own, and one can be added if a record field needs it.
- **How petal learns a file's kind.** It can read `Entry_Kind` from a directory that has it, but some directories, such as `isofs`'s, don't, and asking a directory whether it does is a probe. As built for `>` (#1317), petal asks the directory's writable interface for the `Entry_Kind` and `Create_File_Of_Kind` caps alone, and takes a directory that doesn't give them, or fails the call, to make and hold only ordinary files.
- **How a creator reaches the kind's writable interface.** `Create_File_Of_Kind (Name, Kind)` returns a `Files.Writable_File`, and generated conversions only go from an interface to its ancestors. The creator knows the kind it asked for, and can open the kind's client on the cap it was given, which nothing checks; a create for each kind would be checked, but would change the directory's interface with every kind.
- **Changing a file's kind,** such as serving a list written with `>` as records: answered by #1317 for a new file, which petal creates as a record file when a command's output carries records (section 5). An existing file keeps its kind, and nothing converts one yet.

## Follow-up work

- #731 and #732: `Values.Value`, and the value kinds and their spellings (sections 3 and 7).
- #1156: `Text.Lines`, in the file command (section 6).
- #1155: kinds in directories, the kinds command, and the directory interfaces that create a file of a kind and give its kind (section 1).
- #1157: `Records.Sequence`, the records command, and the generic by row (sections 4 and 5).
- ADR 0048 section 6: the amendment above.
- The Rose Book: `files.adoc`, on what kinds of file there are.
