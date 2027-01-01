# 57. URLs name things to read

- **Status:** Accepted
- **Date:** 2026-12-04
- **Revised:** 2026-12-05, before it was built: `http` is given `http_reader`'s launch cap when it is launched, as `directory` is given `file`'s, since ADR 0029's installed caps aren't built yet; and the transfer process is `http_reader`, as program directories are named (section 4, Implementation)
- **Related:** #1382 (this decision), #1431 (writing to a URL), #1432 (`DELETE`), #301 (TCP), #1384 (`copy` into a directory), #1385 (`copy` reads a `Streams.Reader`), [ADR 0007](0007-networking.md) (networking), [ADR 0010](0010-resources.md) (resources), [ADR 0011](0011-end-of-file-at-the-console.md) (end of stream), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), [ADR 0042](0042-configuration-as-a-tree.md) (readables), [ADR 0044](0044-petal-paths-as-uri-references.md) (paths as URI references), [ADR 0026](0026-commands-commit-their-own-versions.md) (versions), [ADR 0071](0071-tls-1-3.md) (https)
- **Amends:** [ADR 0044](0044-petal-paths-as-uri-references.md), sections 5 and 6, where every scheme is refused and schemes are left for later; [ADR 0007](0007-networking.md), section 3, where a command that fetches one URL takes a `Network.Service`
- **Amended by:** #1431, where a URL can also be written, as the target of `copy`: a scheme gives a `Streams.Writable`, petal opens a target on it, and each target is a `PUT` by an `http_writer` process (sections 1, 2, 5, 6 and 7); #1432, where a URL can be removed: `remove` takes a `Common.Removable`, petal serves one for a path, and a scheme gives one for a URL, which is a `DELETE` by `http_writer` (sections 1, 2, 5, 6 and 8)

## Context

Rose has TCP (#301), but no way for a user to fetch anything with it. #1382 first planned a `curl` command. It would have needed its own argument type in idle and its own HTTP code, and it would have held network caps for the whole of its run.

Since then, the parts of a different plan have arrived:

- **A petal path is a URI reference** (ADR 0044). `//home/docs/notes` is the form of `http://example.org/notes` without the scheme, and section 6 of ADR 0044 sketches a scheme as a cap that petal holds and that resolves the rest of the word, as a table name names a directory cap. For now petal refuses every word with a `:` before its first `/` (section 5), so that adding a scheme later can't change what an existing word means.
- **`copy` reads a `Streams.Reader`** (#1385). Petal resolves the source word and opens a reader on it, so `copy` never sees what the source is. `cat` and `more` take readers too.
- **`Streams.Readable`** is something that readers can be opened on, each from the beginning (ADR 0042). A file is one.
- **`net` serves connections** as `Network.Connection` caps: byte streams, where an empty `Read` is the end of the stream (ADR 0011). A connection has no `Notify`, so a process that reads one waits in a call to `net`, and while it waits it can't receive (ADR 0007, section 2). ADR 0007, section 3, leaves a server that serves connections to a later design.
- **`Network.Service`** grants one address and one port. ADR 0007 kept it as the narrowest grant, though nothing used it yet.

The user's decisions on #1382: a file is a special case of a URL; `copy http://host/file .` works with no new command; the command gets only the URL named on its command line, as a cap that petal supplies; there is no idle change; and plain HTTP comes first.

## Decision

### 1. Petal has a table of schemes

Petal keeps a table of scheme caps, next to its table of named directories.

- **A word with a `:` before its first `/` names a scheme,** as now. If the scheme is in the table, petal asks its cap for the whole word. If it isn't, the word is refused, as ADR 0044, section 5, refuses it now.
- **Schemes are compared without regard to case,** as RFC 3986 (section 3.1) says, and are written in lower case.
- **The scheme cap gets the whole word,** `http://example.org/notes`, scheme included. One server can then serve more than one scheme, as an `https` scheme would want, and the word it reports in an error is the word that was typed.
- **Nothing else changes.** `//name/path`, `/path` and relative paths resolve as ADR 0044 says. A network word for an `in Network.Host` or `in Network.Service` argument is parsed for that type, as ADR 0007, section 11, says, and is never looked up as a scheme.
- **The run-time system doesn't resolve schemes.** `Rose.Paths` (ADR 0045) still refuses them, so `Ada.Text_IO` opens only files.

```ada
interface Files.Scheme is
   function Get_Readable (Reference : String) return interface Streams.Readable;
   function Get_Writable (Reference : String) return interface Streams.Writable;
   function Get_Removable (Reference : String) return interface Common.Releasable_Removable;
end Files.Scheme;
```

`Get_Readable` raises for a word it can't resolve: one it can't parse, a host that doesn't resolve or that the scheme may not reach, or a port out of range. `Get_Writable` raises for the same words, and gives something that targets can be opened on (section 7). `Get_Removable` raises for the same words, and gives something that removes what the word names (section 8). Amended by #1431, which added `Get_Writable`, and by #1432, which added `Get_Removable`.

### 2. What petal does with a URL depends on the argument

A URL resolves to a `Streams.Readable` or a `Streams.Writable`, not to a file, so it is accepted only where something is read, or where a command replaces all of what it writes to (amended by #1431: a URL was accepted only where something is read):

- **An `in Streams.Reader` argument,** such as `copy`'s source or `cat`'s input: petal opens a reader on it, and releases the reader when the command ends, as it does for a file (#1385).
- **An `in Streams.Readable` argument:** petal passes the cap.
- **An `in Streams.Transactional_Rewritable` argument,** such as `copy`'s target: petal asks the scheme for a `Streams.Writable`, opens a target on it, and releases the target when the command ends, as it releases a file's version (section 7).
- **An `in Common.Removable` argument,** such as `remove`'s: petal asks the scheme for a `Common.Releasable_Removable`, and releases it when the command ends (section 8). Added by #1432.
- **Anywhere else,** such as an `in Files.File` or writable argument, a directory argument, `cd`, or an output redirection, the word is refused: `'http://example.org/notes': names something to read, not a file`.

`copy http://example.org/notes .` names its target after the URL's last segment, as #1384 does for a path, and `copy notes.txt http://example.org/upload/` writes to `http://example.org/upload/notes.txt`.

### 3. The `http` process

`http` is a persistent process, launched by init like `dns`. It serves the `http` scheme.

```ada
interface Network.HTTP is
   function Get_Scheme
     (Hosts    : interface Network.Remote_Hosts;
      Resolver : interface Network.Resolver)
      return interface Files.Scheme;
end Network.HTTP;
```

- **Its role, `Network.HTTP_Service`, is public,** like `Network.Remote_Hosts_Service` (ADR 0007, section 10).
- **Petal makes its own scheme cap.** At start, petal calls `Get_Scheme` with its own `Remote_Hosts` and `Resolver`, and puts the cap it gets in its table as `http`.
- **`http` holds no network caps of its own.** A scheme cap reaches the hosts that the `Remote_Hosts` it was made from reaches, and no others, so a petal given a restricted `Remote_Hosts` gets a restricted `http` scheme without any further step. As with `dns` (ADR 0007, section 4), the scheme can't widen authority.
- **`Get_Readable` resolves the host at once.** It looks an address up with `Get_Host`, or a name with `Resolve`, and asks the host for a `Network.Service` on the port. A host that doesn't resolve, or that the scheme may not reach, fails in petal, before the command runs. `http` waits for `dns` while a name resolves, which `dns` answers from its cache or within its own timeout.
- **The URL object holds the `Network.Service` and the path.** It is a `Streams.Readable`, and holds authority, not state.

### 4. Each transfer is a process

`Open_Reader` on a URL object launches `http_reader`, gives it the URL object's `Network.Service` and the request, and returns the `Streams.Releasable_Reader` that `http_reader` serves. It doesn't wait for the far end.

- **`http` never reads a connection,** so a slow or silent server stalls only the one transfer that is reading from it, and never `http`, which serves every petal. A process for each transfer is how a server that serves connections works until connections can signal, or until servers have tasks (ADR 0043).
- **`http_reader` holds one `Network.Service`:** one address and one port. It is the first user of the narrowest network grant (ADR 0007, section 3).
- **At its first `Read`,** `http_reader` connects, sends the request, and reads the status line and the headers. If the connection fails, or the status isn't 2xx, or the response can't be parsed or uses a transfer encoding that `http_reader` doesn't know, that `Read` raises.
- **Each `Read` returns some of the body.** An empty `Read` is the end of the stream (ADR 0011): when `Content-Length` bytes have been read, or when the far end closes, if there is no `Content-Length`.
- **`Release` closes the connection,** and `http_reader` ends.
- **Each reader is a new request,** so a URL can be read twice, and two readers on one URL are two transfers.
- **`http` is launched with `http_reader`'s launch cap,** an argument `Reader_Launch : in Processes.Launch`, which init finds in the command map, as `directory` is launched with `file`'s. An installed launch cap (ADR 0029) would do the same, once installed caps are built.
- **`http_reader` ends itself** once the reply to `Release` has gone: `Release` raises a signal to its own process (ADR 0006), and the process ends when it is sent.

The command holds only the reader. It holds no network cap, and can't reach any other host, port or path.

### 5. What `http` speaks, for now

- **URLs:** `http://HOST[:PORT][/PATH]`. HOST is an address or a name, the port defaults to 80, and the path to `/`. A query (`?...`) is part of the path, and a fragment (`#...`) is dropped, as a client never sends one.
- **Requests:** `GET PATH HTTP/1.1`, with the headers `Host` and `Connection: close`.
- **Responses:** HTTP/1.0 and HTTP/1.1, with or without `Content-Length`.
- **Out of scope for now:** HTTPS, redirects, chunked transfer encoding in a response, compression, methods other than `GET`, `PUT` and `DELETE`, and request headers given by the user. Amended by #1431: writing to a URL was out of scope, and `PUT` is section 7. Amended by #1432: `DELETE` is section 8.

### 6. Restore

- **Scheme caps and URL objects keep working.** They hold authority, not state (ADR 0007, section 6).
- **A transfer in progress fails.** `net` resets its connection at a restore, so `http_reader`'s next call to `net` fails, and so does the `Read` it is serving. The command sees the failure, as with any stream that ends early.
- **A write in progress fails,** in the same way. The server never receives the final chunk (section 7), and the command's commit fails. Added by #1431.
- **A removal in progress fails,** in the same way, and whether the server removed the resource is unknown: the `DELETE` may have arrived before the connection was reset. A second `remove` that fails with 404 says that it has gone. Added by #1432.

### 7. Writing to a URL

Added by #1431. `copy notes.txt http://example.org/notes.txt` sends the file in a `PUT`. The URL names the file to write, and a `PUT` replaces the file if it exists and makes it if it doesn't, which is what `copy` does to its target. A status that isn't 2xx fails the copy. There is no new command: petal resolves the target word through the scheme, as it resolves the source word.

**What `copy` takes.** `copy` uses four operations of its target: `Rewrite`, the writer's `Write` and `Release`, and `Commit`. A URL can't be a `Files.Transactional_Writable_File`, since it has no size and can't be read back or appended to, so those operations get interfaces of their own, which a file's version and a URL's target both are:

```ada
interface Streams.Rewritable is
   function Rewrite return interface Streams.Releasable_Writer;
end Streams.Rewritable;

interface Streams.Transactional_Rewritable
  : Streams.Rewritable, Common.Transactional, Common.Resource
is
end Streams.Transactional_Rewritable;
```

- **`Rewrite` moves up.** It moves from `Files.Writable_File` to `Streams.Rewritable`, which `Files.Writable_File` descends from; `Append` stays. `Files.Transactional_Writable_File` descends from `Streams.Transactional_Rewritable` as well, so a version is one, with no change to the file server.
- **`copy`'s target becomes `in Streams.Transactional_Rewritable`.** A file target resolves as before, to a version of the file (ADR 0026, #1384), since a version is a descendant. When a write fails, `copy` no longer reports the target's size (#754), since a target has none.

**Petal opens the target.**

```ada
interface Streams.Writable is
   function Open_Target return interface Streams.Transactional_Rewritable;
end Streams.Writable;
```

For a URL in an `in Streams.Transactional_Rewritable` argument, petal calls the scheme's `Get_Writable`, then `Open_Target`, and releases the target when the command ends. That is how it opens a reader on a source, and how it makes a version of a file target. A URL that ends in `/` names a file in it, after the source's last segment, as #1384 does for a directory.

**Each target is a process.** `Open_Target` launches `http_writer`, gives it the URL object's `Network.Service`, its host field and path, and an https scheme's anchors, and returns the target that `http_writer` serves. `http` serves the URL object's `Streams.Writable`, and never waits on a connection: a `Commit` waits for the server's status, so `http` can't serve the target itself (section 4).

- **`Rewrite`** connects, makes the TLS handshake for https (ADR 0071), and sends `PUT PATH HTTP/1.1` with the fields `Host`, `Transfer-Encoding: chunked`, `Content-Type: application/octet-stream` and `Connection: close`. It returns a writer, and each `Write` is sent as one chunk. A write fails if the connection does, as when the server refuses the request before the body ends.
- **`Commit`** sends the final empty chunk, and reads the status line and the headers. It fails, with the status in the reason, if the status isn't 2xx or the response can't be read. A committed target can be rewritten: the next `Rewrite` is another `PUT`.
- **`Rollback`, or `Release` before a commit,** closes the connection without the final chunk, so the server never has the end of the body. `Release` ends `http_writer`, as it ends `http_reader`.
- **A failed `Commit` can't be tried again,** since the connection is gone. A file's version keeps its changes pending after a failed commit (ADR 0026); a URL's target has nothing left to commit.
- **Chunks, not `Content-Length`.** A `Content-Length` field needs the size of the body before the body is sent, so `http_writer` would have to buffer the whole file, and its memory would limit the size of a file (#760). With chunks, the final empty chunk is the commit.
- **`http_writer` holds what `http_reader` holds:** one service, and for https the anchors. It shares `http_reader`'s message and TLS units.
- **Only `PUT` is sent** for a target. Redirects aren't followed, as for `GET` (section 5). A server that wants a `Content-Length`, or credentials, fails the copy with its status. `DELETE` is section 8.

What the server does with an unfinished body is its own choice. One that writes the body to a temporary file and moves it into place only once the body is complete, as nginx's WebDAV module does, keeps the file it had. Rose can only withhold the final chunk.

### 8. Removing a URL

Added by #1432. `remove http://example.org/scratch/notes.txt` sends a `DELETE`. A 2xx status succeeds. Any other status, 404 included, fails the command, with the status in the reason. There is no new command: `remove` takes what it removes by interface, and petal resolves a path or a URL to it.

**What `remove` takes.**

```ada
interface Common.Removable is
   procedure Remove;
end Common.Removable;

interface Common.Releasable_Removable
  : Common.Removable, Common.Resource
is
end Common.Releasable_Removable;
```

- **`remove`'s argument becomes `Target : in Common.Removable`,** in place of `Name : String` and `Directory : in Files.Writable_Directory`. `remove NAME [DIRECTORY]` becomes `remove PATH`, so `remove //home/docs/notes.txt` removes what `remove notes.txt //home/docs` removed, and `remove docs/notes.txt` works.
- **The command holds only what it removes,** as it holds only a reader when it reads a URL (section 4). It holds no directory, and no network caps.
- **`remove` reports the reason that `Remove` raises,** which names the path or the URL, since the command no longer has the word.

**A path.** For a path in an `in Common.Removable` argument, petal resolves the path's directory as it resolves an `in Files.Writable_Directory` argument, and finds the path's last segment in it (exactly, #2029).

- **Petal refuses the word** if there is no such entry, or if the entry isn't a file, with the reasons that `remove` gives now: `cannot remove 'notes.txt': there is no such entry`, or `it is not a file`. `rmdir` removes a directory.
- **Petal serves the `Common.Removable`,** as it serves pipes. Its `Remove` deletes that entry from that directory with `Delete_File`. Petal deletes its cap when the command ends.
- **It isn't a file,** and claims nothing a file has: it has one operation, and removes one entry. The directory's own `Delete_File` is what removes it, so a directory that refuses a removal refuses it here too.

**A URL.** For a URL, petal calls the scheme's `Get_Removable`, which resolves the host at once, as `Get_Readable` does, so a host that doesn't resolve fails in petal, before the command runs. `Get_Removable` launches `http_writer` for a `DELETE`, gives it the URL object's `Network.Service`, its host field and path, and an https scheme's anchors, and returns the `Common.Releasable_Removable` that `http_writer` serves. Petal releases it when the command ends, and `Release` ends `http_writer`.

- **`Remove`** connects, makes the TLS handshake for https (ADR 0071), and sends `DELETE PATH HTTP/1.1` with the fields `Host` and `Connection: close`. It reads the status line and the headers, and fails, with the status in the reason, if the status isn't 2xx or the response can't be read. Each `Remove` is a request of its own.
- **`Release` before a `Remove`** sends nothing. There is no `Rollback`: once the request has gone, the server may have acted on it.
- **`http` never sends the `DELETE`,** since `Remove` waits for the server's status (section 4).
- **`http_writer` sends it,** since it holds what a `DELETE` needs, one service and for https the anchors, and `http` already holds its launch cap, so init and the installer don't change. It serves a different object for a `DELETE` than for a `PUT`, as a reader and a target are different objects (section 7): only the program, its message unit and its TLS unit are shared. The launch says which it serves.
- **`http_writer` is launched when the word resolves,** before the command runs, as it is for a target.
- **A URL that ends in `/`** is removed as it is written. `remove` has no source to name a file after.

What the server does with a `DELETE` is its own choice. nginx's WebDAV module (`dav_methods DELETE`) removes the file, and answers 404 for one that isn't there.

## Consequences

**Benefits**

- **No new command.** `copy`, `cat`, `more` and every other command that takes a reader read a URL, and none of them contains HTTP code.
- **The least authority at each step.** The command holds a reader, `http_reader` holds one service, and `http` holds only what each petal gave it.
- **The scheme table is general.** An `https` scheme, or any other, is another cap in petal's table, with no change to commands or to idle.
- **A failure is contained.** A stalled or failed transfer affects one process and the command reading from it.
- **Files move out of Rose as easily as in** (#1431). `copy` writes to a URL, with no new command and no HTTP code in `copy`.
- **Files posted to a server can be cleaned up from Rose** (#1432). `remove` removes a URL with no HTTP code in `remove`, and takes a path, not a name and a directory.

**Costs**

- **A process for each transfer.** A launch is much more expensive than a request, and isn't worth it for many small reads; it is enough for fetching a file.
- **Errors come late.** A bad status is reported at the first `Read`, not at `Open_Reader`, so a command sees it as a failed read.
- **`http` waits for `dns`** while a name resolves, and serves no one else meanwhile.
- **A URL isn't a file.** It has no size and can't seek, so a command that takes an `in Files.File`, such as an editor, can't open one.
- **Petal takes one more role,** `Network.HTTP_Service`, and holds one scheme cap.
- **Without a read timeout in `net`,** a server that accepts the connection and then sends nothing holds `http_reader` and the command until the user interrupts it. ADR 0007, section 5, lets `net` time out a held request, and `net` doesn't yet.
- **Whether a failed write leaves the server's file as it was is up to the server** (section 7). Rose withholds the final chunk; a server that writes the body in place keeps what arrived.
- **A failed write to a URL can't be committed again,** unlike a file's version.
- **`Files.Writable_File` changes,** as `Rewrite` moves to `Streams.Rewritable`. There are no updates from 0.5 to 0.6 (PR #2165), so nothing that runs holds the old form.
- **`remove`'s usage changes** (#1432). `remove NAME [DIRECTORY]` becomes `remove PATH`. Nothing in the scripts or the book uses the two-argument form.
- **Petal serves one more kind of object,** so removing a file waits for petal's server task as well as for the directory.
- **Whether a removal in progress at a restore happened is unknown** (section 6).

## Alternatives considered

- **A `curl` command,** as #1382 first planned. It needs its own HTTP code, its own argument type in idle, and network caps for the whole of its run, and every other command that reads would still be unable to read a URL.
- **An idle argument type for URLs.** Petal already resolves words by the argument's type, and a URL resolves to a reader, which commands already take.
- **One `http` process that reads every connection itself.** It would be blocked in `net` for as long as any server took to answer, and would serve no one meanwhile. It needs connections that signal, which ADR 0007 leaves for later, or tasks (ADR 0043), which are 0.6.0's.
- **Petal speaks HTTP.** Petal would wait on the network, and hold the network caps that a command shouldn't need.
- **A scheme cap that init makes, with its own `Remote_Hosts`.** One cap for everyone is simpler, but it would reach every host even from a petal with a restricted `Remote_Hosts`.
- **A URL as a `Files.File`.** `Size` could come from `Content-Length`, and a seekable reader from `Range` requests, but nothing needs either yet. A scheme can return a descendant of `Streams.Readable` later, through a new operation, without changing this one.
- **Passing the scheme cap the word without its scheme.** The cap would have to be told its own scheme to report an error, and one server couldn't serve two schemes through one cap.
- **A URL target as a `Files.Transactional_Writable_File`** (#1431). It would claim a size, readers, seeking and `Append`, which a URL hasn't got.
- **`http` serves the target.** Its `Commit` would wait for the server's status, and `http` would serve no one meanwhile.
- **A `Content-Length` request,** with the body buffered first. It limits the size of a file to what `http_writer` can hold.
- **`http_reader` with a method.** One program, but a reader and a target are different objects, and the two share their units anyway.
- **A new command, such as `put`.** Every command that writes a whole file would then need its own, which is the case against `curl` above.
- **A URL object with a `Delete` operation, and a second form of `remove`** (#1432). A command has one form, and `remove` would have to know what it removes, which is what taking it by interface avoids.
- **A separate command, such as `delete`.** The case against `put` above.
- **Writable directories serve entry objects,** through a new operation such as `Get_Entry`. Every writable directory server would need it, for the object that petal can serve with the `Delete_File` that each already has.
- **Keeping `remove NAME DIRECTORY`, with a URL ending in `/` as the directory.** A URL isn't a directory, and serving it as one would claim listing and lookup that it hasn't got.
- **A process of its own for `DELETE`,** such as `http_remover`. One more installed program, and one more launch cap for `http`, for the units that `http_writer` has.

## Open questions

- **Whose bank pays for a transfer?** `http_reader` is launched by `http`, so its pages come from `http`'s bank, not from the bank of the user who asked for it (ADR 0014, ADR 0015). The request could carry the caller's bank, as a launch through petal does.
- **Replacing `http`** (ADR 0032). Its state is its scheme and URL objects, which hold caps. Whether a replacement hands them over is left to #1262's work on `net`.
- **Redirects.** Following one may lead to another host, which the scheme cap can check against its `Remote_Hosts`, but `http_reader` holds only one service. Either `http` follows redirects before the transfer, or `http_reader` reports the new URL.

## Implementation

1. IDL: `Files.Scheme`; `Network.HTTP`, and its role `Network.HTTP_Service`.
2. `http`, in `src/drivers/http`: serves `Network.HTTP`, `Files.Scheme` and the URL objects' `Streams.Readable`, and launches `http_reader`.
3. `http_reader`: one transfer, serving `Streams.Releasable_Reader`, with the HTTP parsing in a unit that the host tests cover.
4. Petal: the scheme table, the `Network.HTTP_Service` role and `Get_Scheme` at start, and the rules in sections 1 and 2. The refusal of unknown schemes keeps its form.
5. Init and the installer: install `http_reader` as a saved program, and launch `http` with its launch cap.
6. Tests: QEMU's `guestfwd` answers `10.0.2.100` port 80 with a fixed response, as it answers port 7 for the connection test (#301). `test-boot` copies a URL and checks the file, and checks that a 404 fails the copy and leaves the target as it was.
7. The Rose Book: URLs in `files.adoc`, next to paths.

Added by #1431:

8. IDL: `Streams.Rewritable`, with `Rewrite` moved from `Files.Writable_File`; `Streams.Transactional_Rewritable`; `Streams.Writable`; `Files.Scheme.Get_Writable`; and `copy`'s target as `in Streams.Transactional_Rewritable`.
9. `http_writer`, in `src/utilities/http_writer`: one `PUT`, serving `Streams.Transactional_Rewritable`, with the chunk encoding in a unit that the host tests cover. `http` serves `Get_Writable` and the URL objects' `Streams.Writable`, and is launched with `http_writer`'s launch cap as well.
10. Petal: URL targets for `in Streams.Transactional_Rewritable` arguments, and a URL that ends in `/`.
11. Init and the installer: install `http_writer`, and launch `http` with its launch cap.
12. Tests: QEMU's `guestfwd` runs a script for each connection to `10.0.2.100` port 80, which records the request. `test-boot` copies a file to a URL and checks the body that arrived, and checks that a 4xx status fails the copy.
13. The Rose Book: writing to a URL, next to reading one.

Added by #1432:

14. IDL: `Common.Removable`; `Common.Releasable_Removable`; `Files.Scheme.Get_Removable`; and `remove`'s argument as `Target : in Common.Removable`.
15. `http_writer`: launched for a `DELETE`, serving `Common.Releasable_Removable`, with the request in the unit that the host tests cover. `http` serves `Get_Removable`.
16. Petal: path and URL words for `in Common.Removable` arguments, and the object that removes a path, with `remove`'s reasons for a word it refuses.
17. `remove`: calls `Remove`, and reports the reason it raises.
18. Tests: the `guestfwd` script answers a `DELETE` with 204 for a file it holds, and 404 for one it doesn't. `test-boot` removes a URL and checks that the script recorded a `DELETE` with the path, checks that removing it again fails, and removes a file by its path.
19. The Rose Book: `remove` takes a path or a URL.
