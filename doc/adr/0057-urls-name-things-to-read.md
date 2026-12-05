# 57. URLs name things to read

- **Status:** Proposed
- **Date:** 2026-12-04
- **Revised:** 2026-12-05, before it was built: `http` is given `http_reader`'s launch cap when it is launched, as `directory` is given `file`'s, since ADR 0029's installed caps aren't built yet; and the transfer process is `http_reader`, as program directories are named (section 4, Implementation)
- **Related:** #1382 (this decision), #301 (TCP), #1384 (`copy` into a directory), #1385 (`copy` reads a `Streams.Reader`), [ADR 0007](0007-networking.md) (networking), [ADR 0010](0010-resources.md) (resources), [ADR 0011](0011-end-of-file-at-the-console.md) (end of stream), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), [ADR 0042](0042-configuration-as-a-tree.md) (readables), [ADR 0044](0044-petal-paths-as-uri-references.md) (paths as URI references)
- **Amends:** [ADR 0044](0044-petal-paths-as-uri-references.md), sections 5 and 6, where every scheme is refused and schemes are left for later; [ADR 0007](0007-networking.md), section 3, where a command that fetches one URL takes a `Network.Service`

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
end Files.Scheme;
```

`Get_Readable` raises for a word it can't resolve: one it can't parse, a host that doesn't resolve or that the scheme may not reach, or a port out of range.

### 2. What petal does with a URL depends on the argument

A URL resolves to a `Streams.Readable`, not to a file, so it is accepted only where something is read:

- **An `in Streams.Reader` argument,** such as `copy`'s source or `cat`'s input: petal opens a reader on it, and releases the reader when the command ends, as it does for a file (#1385).
- **An `in Streams.Readable` argument:** petal passes the cap.
- **Anywhere else,** such as an `in Files.File` or writable argument, a directory argument, `cd`, or an output redirection, the word is refused: `'http://example.org/notes': names something to read, not a file`.

`copy http://example.org/notes .` names its target after the URL's last segment, as #1384 does for a path.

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
- **Out of scope for now:** HTTPS, redirects, chunked transfer encoding, compression, other methods, request headers given by the user, and writing to a URL.

### 6. Restore

- **Scheme caps and URL objects keep working.** They hold authority, not state (ADR 0007, section 6).
- **A transfer in progress fails.** `net` resets its connection at a restore, so `http_reader`'s next call to `net` fails, and so does the `Read` it is serving. The command sees the failure, as with any stream that ends early.

## Consequences

**Benefits**

- **No new command.** `copy`, `cat`, `more` and every other command that takes a reader read a URL, and none of them contains HTTP code.
- **The least authority at each step.** The command holds a reader, `http_reader` holds one service, and `http` holds only what each petal gave it.
- **The scheme table is general.** An `https` scheme, or any other, is another cap in petal's table, with no change to commands or to idle.
- **A failure is contained.** A stalled or failed transfer affects one process and the command reading from it.

**Costs**

- **A process for each transfer.** A launch is much more expensive than a request, and isn't worth it for many small reads; it is enough for fetching a file.
- **Errors come late.** A bad status is reported at the first `Read`, not at `Open_Reader`, so a command sees it as a failed read.
- **`http` waits for `dns`** while a name resolves, and serves no one else meanwhile.
- **A URL isn't a file.** It has no size and can't seek, so a command that takes an `in Files.File`, such as an editor, can't open one.
- **Petal takes one more role,** `Network.HTTP_Service`, and holds one scheme cap.
- **Without a read timeout in `net`,** a server that accepts the connection and then sends nothing holds `http_reader` and the command until the user interrupts it. ADR 0007, section 5, lets `net` time out a held request, and `net` doesn't yet.

## Alternatives considered

- **A `curl` command,** as #1382 first planned. It needs its own HTTP code, its own argument type in idle, and network caps for the whole of its run, and every other command that reads would still be unable to read a URL.
- **An idle argument type for URLs.** Petal already resolves words by the argument's type, and a URL resolves to a reader, which commands already take.
- **One `http` process that reads every connection itself.** It would be blocked in `net` for as long as any server took to answer, and would serve no one meanwhile. It needs connections that signal, which ADR 0007 leaves for later, or tasks (ADR 0043), which are 0.6.0's.
- **Petal speaks HTTP.** Petal would wait on the network, and hold the network caps that a command shouldn't need.
- **A scheme cap that init makes, with its own `Remote_Hosts`.** One cap for everyone is simpler, but it would reach every host even from a petal with a restricted `Remote_Hosts`.
- **A URL as a `Files.File`.** `Size` could come from `Content-Length`, and a seekable reader from `Range` requests, but nothing needs either yet. A scheme can return a descendant of `Streams.Readable` later, through a new operation, without changing this one.
- **Passing the scheme cap the word without its scheme.** The cap would have to be told its own scheme to report an error, and one server couldn't serve two schemes through one cap.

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
