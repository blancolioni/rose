# 75. Binding an interface's operations by endpoint id

- **Status:** Proposed
- **Date:** 2026-12-22
- **Amends:** [ADR 0031](0031-updating-an-installation.md), sections 2 and 7 (what a release may add, and the bridge)
- **Related:** #1982 (this decision), #1984 (`Get_Pages` folds into `Get`, and positions are checked), #1953 (the bridge from 0.5.N), [ADR 0001](0001-capability-revocation.md) (derivation records), [ADR 0023](0023-kernel-capability-table.md) (the kernel capability table), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0034](0034-interface-packages.md) (interface packages), idle#101 (the interface cap's request)

## Context

### How a client gets an interface's caps today

A cap names one operation of one object. Its endpoint id is a hash of the operation's name and parameters (#736), or the IDL pins it, so it doesn't depend on where the operation is declared. ADR 0032 builds on this: a client's caps reach a new version of a server because they name an object id, an endpoint id and an identifier, never a position.

A client gets those caps from an **interface cap**. The generated `Open` asks the interface cap for caps by position: it sends three words, an ancestor (0 for the interface itself), the index of the first cap and how many, and the server replies with up to four caps, in the order of the interface's index constants (idle#101). Inherited operations come first. Every server answers this request with its own copy of the code: each generated server has one handler per interface, the kernel answers it for `Processes.Kernel_Process`, and hand-written servers answer it for theirs.

### What broke

#1835 added `Get_Pages` to `Storage.Region_Access`. In its child `Storage.Region` (`Storage.Region_Access`, `Common.Resource`), `Release` moved from position 4 to 5 and `Create_Subregion` from 5 to 6. A 0.5 program asks a 0.6 store for the caps at 0.5's positions, so when it asks for `Release` it gets `Get_Pages`, and when it asks for `Create_Subregion` it gets `Release`. On 0.5.0-rc1's fixture, with restore's series check patched to accept it, the update replaced none of its 132 servers, and three region self tests failed (#1982). On the commit before #1835, everything worked.

No endpoint id changed. Only positions did, and positions are the one part of the protocol that the ids were meant to make unnecessary.

The same break happens within a series. ADR 0031 section 2 lets a release add operations, and an operation added to an interface that has children moves every position after it in each child. No test sees it, because the fixture tests use the fixture of the build's own series, and before that series' first release candidate there is none.

### Constraints

- **Rights are caps.** Holding an interface cap is the right to call its operations on that object; a client mustn't get anything more from it, and nothing should be harder to revoke than the interface cap it came from (ADR 0001).
- **Servers are single-threaded**, and every round trip to one is a context switch.
- **A process has at most `Max_Process_Endpoints`, 128, registered endpoints** (#1199), and its endpoint table is saved in the kernel's tables.
- **Old clients keep running.** A restored 0.5.N program asks by position, and nothing can change that program.

## Decision

### 1. A client binds operations by endpoint id, and the kernel answers

**Binding** turns an interface cap into caps for some of its operations, named by endpoint id. It is a kernel operation on the meta cap, not a call to the server:

- **The request** sends the interface cap and up to four endpoint ids (two words each, eight words in all).
- **The reply** has a cap for each id, in the same order, or the null cap for an id that the interface doesn't have.
- **The kernel checks membership** (section 2): it makes a cap only for an endpoint that the server declared part of that interface. Nothing else can be reached from an interface cap.
- **The server isn't involved.** Binding doesn't switch to the server, so it costs a system call, not a round trip, and works while the server is busy or blocked.

A bound cap names the same server process, the operation's endpoint index in that process and the interface cap's identifier. The kernel takes the rest from the interface cap and the endpoint:

- **Access flags** are the interface cap's.
- **The derivation record** is the interface cap's own (ADR 0001, section 1). Rescinding the grant that gave the interface cap also revokes every cap bound from it, and binding spends no records.
- **The rescinded count** is the operation endpoint's current count, so rescinding the server's own endpoint cap still revokes every copy, as now.

### 2. A server declares each interface's members when it registers them

The kernel's table of a process's endpoints gets, for each interface endpoint, the set of endpoints that belong to it. With at most 128 endpoints a process, the set is a 128-bit mask over the process's endpoint indices: 16 bytes for each entry. An operation is in the set of every interface that has it, so an inherited operation is in the parent's set and the child's.

`Rose.Server` already registers all of an interface's endpoints together, when it attaches the first object of that interface. The generated code then names the interface's members, inherited ones included, in the same step, through a new operation on the cap that creates endpoints. A member registered later, such as an operation that a new version adds (ADR 0032, section 6), is added to the set when it is registered.

A server can only declare its own endpoints, and only into its own interfaces. The set is in the kernel's tables, so it is saved and restored with the endpoint table, and moves with it when ADR 0032's swap gives a new version the old version's table. The new version can add members, never remove them.

**Kernel interfaces.** For caps that the kernel serves itself, such as `Processes.Kernel_Process`, the kernel binds from its own fixed tables, as its positional handler does today.

**Servers built before this ADR.** Membership is a fact about the IDL, not about a server: an interface's endpoint id and its operations' ids are hashes of their names, the same in every build. So the build generates a table of every interface in the tree, retired ones included, with its members' ids, and `restore` uses it. For each interface endpoint of a restored process that declared no members, it declares the members that the table lists and the process has registered. A 0.5.N server that the update doesn't replace, such as `exec`, can then be bound like a new one. The only servers that can't be bound are those whose interfaces aren't in the tree: programs with their own IDL, built before this ADR.

### 3. The generated client binds, and calls nothing it lacks

The generated `Open` binds every operation of the interface, inherited ones included, by the endpoint ids it was built with, four to a call: `Storage.Region`, with seven operations, takes two system calls and no server calls.

- **An operation the server lacks** gets the null cap. The generated stub for it fails the call with `Invalid_Operation` without invoking the cap, and the client has a generated function to ask whether the operation is there. So a newer client works with an older server, and finds out which operations it can't use when it opens the interface, not when it calls one.
- **An interface cap the kernel can't bind,** because nothing declared its members (section 2), makes `Open` fall back to today's request by position.

Servers keep answering the positional request, because programs built before this ADR still send it (section 6).

### 4. An endpoint id keeps one meaning

Binding by id is only as reliable as the ids. A new parameter, or a changed one, already gives a new id. A change of behaviour under the same name and parameters must not: it is a new operation, with a new name, and the old one is retired as ADR 0031 section 2 says. This was the practice. ADR 0031 section 2 is amended to say it.

### 5. What a release may add, until positions are gone

While old clients open interfaces by position, the positions they know must stay. A release may add an operation only to an interface with no children, or in a new interface that descends from the one it extends, which the client binds instead, as ADR 0032 section 6 describes. Adding to a parent with children waits until no client that can still be running opens it by position (section 6). #1984 put `Storage.Region` back at 0.5's positions. A new interface for `Get_Pages` would not have been enough, since mem is handed plain `Region_Access` caps by elf, restore and `Rose.Shared_Regions`, so `Get_Pages` became a `Get` of more than a page instead. `scripts/check-interface-positions` fails the build when an operation of the release that the series updates from has moved.

### 6. Taking out the positional request

The positional request can go only when no program that sends it can still be running, and that is later than the next series:

- **Replaced servers are rebuilt** at each update (ADR 0031, section 5), so from 0.6's update on they bind.
- **`exec` and the command registry aren't replaceable** (ADR 0032, section 2). A system installed with 0.5 keeps its 0.5 `exec` through every later update, and that `exec` opens `store`'s regions by position. Transient commands are started from the installed images each time, so they are as new as the last update, but these two are not.

So:

- **0.6** declares members and binds, and its clients fall back to positions for servers that nothing declared. Its servers answer positional requests, for 0.5.N's programs.
- **Servers keep answering positional requests,** and section 5 keeps applying, until no process built before 0.6 can be running: once `exec` and the registry are replaceable, which ADR 0031 section 7 already allows a release to make them, or once a series updates only from installs that started on 0.6 or later. That is decided then, in an amendment.
- **Clients stop falling back** at the same point, for the interfaces in the tree. A program with its own IDL keeps the fallback while one built before this ADR can be running.

### 7. Old programs run against new servers on every build

`test-restore-fixture` and `test-update-fixture` run on every build against the bridge release's fixture, as well as against the series' own once it exists, rather than passing with a note until the series' first release candidate. That is the only test in which programs built by an earlier release call this build's servers, and it is the one that found #1982. Until 0.5.N is chosen it uses 0.5.0's fixture, once 0.5.0 is released (#1953).

## Consequences

- **Opening an interface no longer depends on positions** for any client built from now on. Inheritance, the order of declarations and operations added in later releases stop mattering.
- **One implementation.** Binding is in the kernel, and declaring members is in generated code, so no server writes its own interface handler any more, and a hand-written one can't get positions wrong.
- **Opening is cheaper.** An interface of n operations takes ⌈n/4⌉ system calls instead of ⌈n/4⌉ round trips to its server.
- **Servers keep fewer caps.** The kernel makes bound caps, so a server needn't keep a cap for each endpoint and identifier (`Rose.Server.Set_Instance_Cap`) to hand out. Whether it still keeps them, for `Remove_Instance`, is for the implementation.
- **The kernel's tables grow.** 16 bytes an endpoint, about 2 KiB for a process with every endpoint registered, and the kernel's table version goes to 18. `restore` reads 0.5.N's version 16 and 0.6's version 17, which have no members, and declares them from the tree's table (section 2).
- **Revocation follows the interface cap.** A bound cap shares the interface cap's derivation record, which is what a holder would expect, and costs nothing.
- **Positions stay for a long time.** Section 5 applies until no process built before 0.6 can be running (section 6), so for longer than one series: a release can't add an operation to an interface with children. A mechanical check, which lists each interface's operations by position and fails if one changes (like `interfaces/record-fields.txt`), would enforce it. That check is left to an issue.

## Alternatives considered

- **The server answers binding requests** in `Rose.Server`, at a reserved endpoint that every server process has. No kernel change, and the server can refuse an identifier it doesn't own. But each bind is a round trip, at three ids a call (the eight words carry a selector as well), a busy server delays every client that opens one of its interfaces, and every server has to get it right. A hand-written server that answers by hand is the kind of copy that broke here.
- **A per-interface binding request generated by idle** (the first plan for #1982): the generated server handler accepts endpoint ids as well as positions. It fixes new clients the same way, but it is written once for each interface and once more for each hand-written server and the kernel, which is the duplication that lets one of them get positions wrong.
- **Keeping positions stable instead** (a frozen position list per interface, new operations always appended at the end of each list, inherited ones included). It works for old and new clients alike and needs no kernel change, but it keeps the protocol positional for good, and every interface carries a history of its declarations.
- **A version handshake:** the client sends its interface's version, and the server answers as that version did. It needs every server to keep every older layout, or adapters for them, which is far more than a set of endpoint ids. Endpoint ids already identify each operation exactly.

## Open questions

- **The call's shape.** Whether declaring members is a new operation on the cap that creates endpoints, or a field of creating one, and the meta endpoint's number.
- **Required operations.** Whether the IDL should mark operations that a client can't do without, so that `Open` fails at once when one is missing, rather than each client checking.
- **Per-object revocation.** Whether servers that drop an object's caps through `Remove_Instance` need anything more once the kernel makes bound caps for them.
- **Programs with their own IDL.** Whether their builds should put their interfaces in a table that `restore` can read too, so that old ones can be bound as the tree's are.
- **Making `exec` and the registry replaceable,** which ends the positional request sooner (section 6). That has its own costs, and is for another issue.

## Steps

1. #1984: `Get_Pages` folds into `Get`, so that `Storage.Region` has 0.5's positions again, and the build checks every position against the release that the series updates from (section 5).
2. Kernel: the member sets in the endpoint table, the operation that declares them, binding on the meta cap, and kernel table version 18, with `restore` reading 16 and 17.
3. idle: generated servers declare each interface's members when they register its endpoints; generated clients bind, with the positional fallback, and a function to ask whether an operation is there. The table of every interface's members for `restore`.
4. `restore`: declares members for restored processes from that table (section 2).
5. The fixture tests run against the bridge release's fixture on every build (section 7), with #1953.
6. ADR 0031 sections 2 and 7 amended, as this ADR says, and the book's chapter on interfaces.