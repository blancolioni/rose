# 75. Binding an interface's operations by endpoint id

- **Status:** Accepted
- **Date:** 2026-12-22
- **Amends:** [ADR 0031](0031-updating-an-installation.md), sections 2 and 7 (what a release may add, and the bridge)
- **Amended by:** #2021, where `Declare_Members` is the `Create_Endpoint` cap invoked without `Recv_Caps`, not a cap of its own (section 2); 2026-12-24, where extending an interface moves the positions of another parent's operations in a child that inherits both, and clients built from 0.6.0 on are not affected (Context and section 5); and 2026-12-24, where 0.6 updates from no earlier series (ADR 0031, section 7), so no program built before 0.6 runs on it, its positions need not be kept, and the positional request can go (sections 5, 6 and 7, and the steps); and 2026-12-25 (#2206), where the positional request and the clients' fallback are gone, and the one request an interface cap still answers, for an ancestor's interface cap, names the ancestor by its interface id (sections 1, 3, 5 and 6, and Consequences)
- **Related:** #1982 (this decision), #1984 (`Get_Pages` folds into `Get`, and positions are checked), #1953 (the bridge from 0.5.N, dropped), [ADR 0001](0001-capability-revocation.md) (derivation records), [ADR 0023](0023-kernel-capability-table.md) (the kernel capability table), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0034](0034-interface-packages.md) (interface packages), idle#101 (the interface cap's request)

## Context

### How a client gets an interface's caps today

A cap names one operation of one object. Its endpoint id is a hash of the operation's name and parameters (#736), or the IDL pins it, so it doesn't depend on where the operation is declared. ADR 0032 builds on this: a client's caps reach a new version of a server because they name an object id, an endpoint id and an identifier, never a position.

A client gets those caps from an **interface cap**. The generated `Open` asks the interface cap for caps by position: it sends three words, an ancestor (0 for the interface itself), the index of the first cap and how many, and the server replies with up to four caps, in the order of the interface's index constants (idle#101). Inherited operations come first. Every server answers this request with its own copy of the code: each generated server has one handler per interface, the kernel answers it for `Processes.Kernel_Process`, and hand-written servers answer it for theirs.

### What broke

#1835 added `Get_Pages` to `Storage.Region_Access`. In its child `Storage.Region` (`Storage.Region_Access`, `Common.Resource`), `Release` moved from position 4 to 5 and `Create_Subregion` from 5 to 6. A 0.5 program asks a 0.6 store for the caps at 0.5's positions, so when it asks for `Release` it gets `Get_Pages`, and when it asks for `Create_Subregion` it gets `Release`. On 0.5.0-rc1's fixture, with restore's series check patched to accept it, the update replaced none of its 132 servers, and three region self tests failed (#1982). On the commit before #1835, everything worked.

No endpoint id changed. Only positions did, and positions are the one part of the protocol that the ids were meant to make unnecessary.

The same break happens within a series. ADR 0031 section 2 lets a release add operations, and an operation added to an interface that has children moves every position after it in each child. That includes the operations of the child's other parents: a child that inherits X and then Y lists X's operations before Y's, so an operation added to X shifts every one of Y's positions in that child, although Y didn't change. Extending an interface can change positions. No test sees it, because the fixture tests use the fixture of the build's own series, and before that series' first release candidate there is none.

### Constraints

- **Rights are caps.** Holding an interface cap is the right to call its operations on that object; a client mustn't get anything more from it, and nothing should be harder to revoke than the interface cap it came from (ADR 0001).
- **Servers are single-threaded**, and every round trip to one is a context switch.
- **A process has at most `Max_Process_Endpoints`, 128, registered endpoints** (#1199), and its endpoint table is saved in the kernel's tables.
- **Old clients keep running.** A restored 0.5.N program asks by position, and nothing can change that program.

## Decision

### 1. A client binds operations by endpoint id, and the kernel answers

**Binding** turns an interface cap into caps for some of its operations, named by endpoint id. The client asks the kernel through the interface cap itself, and the server isn't called:

- **The request** invokes the interface cap with the Bind cap operation (below), with up to four endpoint ids in its data words. An id takes two words on i686 and one on x86_64, so four fit on both.
- **The reply** has a cap for each id, in the same order, or the null cap for an id that the interface doesn't have.
- **The kernel checks membership** (section 2): it makes a cap only for an endpoint that the server declared part of that interface. Nothing else can be reached from an interface cap.
- **The server isn't involved.** Binding doesn't switch to the server, so it costs a system call, not a round trip, and works while the server is busy or blocked.

A bound cap names the same server process, the operation's endpoint index in that process and the interface cap's identifier. The kernel takes the rest from the interface cap and the endpoint:

- **Access flags** are the interface cap's.
- **The derivation record** is the interface cap's own (ADR 0001, section 1). Rescinding the grant that gave the interface cap also revokes every cap bound from it, and binding spends no records.
- **The rescinded count** is the operation endpoint's current count, so rescinding the server's own endpoint cap still revokes every copy, as now.

**The cap operation.** Bits 14 and 15 of the invocation's control word are the `Delete` and `Next_Slot` flags (#1022, #1038). Each asks the kernel to do something with the invoked cap number instead of invoking it, and nothing sets both, so the two bits are one field with four values: 0 invokes the cap, 1 is `Delete`, 2 is `Next_Slot`, and 3, unused until now, is `Bind`. `Rose.Invocation` describes the two bits as that field. The flags keep their names and bit positions, so `src/asm/ARCH/mp.s` and every program built before this ADR are unchanged. Binding needs no cap of its own: the interface cap is the right to bind, as it is the right to call its operations, and every client already holds it. A client built before this ADR never sends `Bind`.

The kernel answers `Bind` on an endpoint cap, and on the caps of interfaces that it serves itself (section 2). On an endpoint cap whose endpoint has no member set, and on any other cap, it fails the call with `Invalid_Operation`, and the client falls back to the request by position (section 3). The server never sees a `Bind`, so a server built before this ADR needs nothing to refuse it.

### 2. A server declares each interface's members when it registers them

The kernel's table of a process's endpoints gets, for each interface endpoint, the set of endpoints that belong to it. With at most 128 endpoints a process, the set is a 128-bit mask over the process's endpoint indices: 16 bytes for each entry. An operation is in the set of every interface that has it, so an inherited operation is in the parent's set and the child's.

**Where the sets are kept.** The sets of all 128 endpoints take 2 KiB, which is more than is left of the page that holds a process's record in a checkpoint: with 128 endpoints and 32 shared slots the record is about 3,860 bytes on x86_64 (`Rose.Checkpoints.Process_Record_Bytes`). So the sets go on a page of their own:

- **In the kernel**, a process gets a member page from the kernel heap when it first declares members. A process that serves no interface has none.
- **In a checkpoint**, the member page follows the process's capability pages, after its open-call page if it has one. A count in the record, which was reserved space before, says whether it is there, as `Open_Call_Page_Count` does for the open-call page (#1068). This is kernel table version 19.

**Declaring members** is a second request on the `Create_Endpoint` cap, `Declare_Members`: the cap invoked without `Recv_Caps`. Registering an endpoint always asks for caps back, so a call without `Recv_Caps` was refused with `Request_Error` until now, and no program sends it. Its data words are the interface's endpoint id followed by member endpoint ids, as many as the eight words hold: three on i686, seven on x86_64. The caller must have registered every endpoint it names, and the interface's endpoint must be one of its own, or the call fails with `Invalid_Endpoint` and declares nothing. Naming a member twice does no harm. Declaring the interface marks it as declared, even with no members, and only a declared interface can be bound. Since it is the same cap, every program that can register endpoints can declare them, with no new role, no new cap in init's fixed lists, and no change to the cap slots of any program (#2021). It isn't a field of the registering request, because an inherited operation belongs to several interfaces: a field would mean a second create of the same endpoint for each further interface, and a cap made by each create that the caller then deletes.

`Rose.Server` already registers all of an interface's endpoints together, when it attaches the first object of that interface. The generated code then declares the interface's members, inherited ones included, in the same step. A member registered later, such as an operation that a new version adds (ADR 0032, section 6), is declared when it is registered.

A server can only declare its own endpoints, and only into its own interfaces. The sets are in the kernel's tables, so they are saved and restored with the endpoint table, and move with it when ADR 0032's swap gives a new version the old version's table. The new version can add members, never remove them.

**Kernel interfaces.** For caps that the kernel serves itself, such as `Processes.Kernel_Process`, the kernel binds from its own fixed tables, as its positional handler does today.

**Servers built before this ADR.** Membership is a fact about the IDL, not about a server: an interface's endpoint id and its operations' ids are hashes of their names, the same in every build. So the build generates a table of every interface in the tree, retired ones included, with its members' ids, and `restore` uses it. `restore` already reads each process's record and sends it to the kernel to recreate the process. For a record of a version before 19, which has no member page, it builds one from the table and sends it with the record: each interface endpoint the process has registered gets the members that the table lists and the process has registered. So `restore` declares nothing through a call of its own. A 0.5.N server that the update doesn't replace, such as `exec`, can then be bound like a new one. The only servers that can't be bound are those whose interfaces aren't in the tree: programs with their own IDL, built before this ADR.

### 3. The generated client binds, and calls nothing it lacks

The generated `Open` binds every operation of the interface, inherited ones included, by the endpoint ids it was built with, four to a call: `Storage.Region`, with seven operations, takes two system calls and no server calls.

- **An operation the server lacks** gets the null cap. The generated stub for it fails the call with `Invalid_Operation` without invoking the cap, and the client has a generated function to ask whether the operation is there. So a newer client works with an older server, and finds out which operations it can't use when it opens the interface, not when it calls one.
- **An interface cap the kernel can't bind,** because nothing declared its members (section 2), makes `Open` fall back to today's request by position.
- **The IDL marks no operation as required.** `Open` succeeds whatever the server lacks. Whether a client can do without an operation is a fact about the client, not the interface, and the same interface has clients that need different parts of it. A client that can't work without an operation asks for it with the generated function after `Open`. One that just calls it gets `Invalid_Operation` raised, as any failing operation is (idle#60).

Servers keep answering the positional request, because programs built before this ADR still send it (section 6).

Amended 2026-12-25 (#2206): there is no fallback. A bind that the kernel refuses, because nothing declared the interface's members or the cap isn't an endpoint's, fails `Open`: the user target raises `Invocation_Error`, and the kernel target leaves the client closed with the error in `Last_Error`. Hand-written clients bind as generated ones do, with `Rose.System_Calls.Bind_Caps` and `Bound_Cap`, and `Init.Calls.Open_Interface` takes the ids it binds. The section 1 sentence on falling back no longer applies.

The interface cap answers one request of its own, in the server: the interface cap of an ancestor, which a client's conversion to the ancestor asks for so that it can pass the narrowed client on. It used to name the ancestor by its position in the interface's list of ancestors, which moves when a parent is added to the interface. It now sends the ancestor's interface id, as a 64-bit word, and the server answers for any of the interface's ancestors with that id; anything else fails with `Invalid_Operation`. `Rose.System_Calls.Ancestor_Cap` sends it for hand-written clients. An interface with no ancestors answers nothing.

### 4. An endpoint id keeps one meaning

Binding by id is only as reliable as the ids. A new parameter, or a changed one, already gives a new id. A change of behaviour under the same name and parameters must not: it is a new operation, with a new name, and the old one is retired as ADR 0031 section 2 says. This was the practice. ADR 0031 section 2 is amended to say it.

### 5. What a release may add, until positions are gone

While old clients open interfaces by position, the positions they know must stay. Extending an interface can move them, and not only its own: in a child that inherits the extended interface X and then another interface Y, every one of Y's positions moves by the operations added to X. So X has children as soon as one interface inherits it, whatever else that interface inherits.

This is fixed from 0.6.0. A client built from 0.6.0 on binds every operation by its endpoint id (section 3), so a position that moves doesn't reach it. The rule below protects only programs built before 0.6.0, which open by position, for as long as one of them can be running (section 6).

A release may add an operation only to an interface with no children, or in a new interface that descends from the one it extends, which the client binds instead, as ADR 0032 section 6 describes. Adding to a parent with children waits until no client that can still be running opens it by position (section 6). #1984 put `Storage.Region` back at 0.5's positions. A new interface for `Get_Pages` would not have been enough, since mem is handed plain `Region_Access` caps by elf, restore and `Rose.Shared_Regions`, so `Get_Pages` became a `Get` of more than a page instead. `scripts/check-interface-positions` fails the build when an operation of the release that the series updates from has moved.

Amended 2026-12-24: 0.6.0 is a fresh install from 0.5 (ADR 0031, section 7), so no program built before 0.6 runs on a 0.6 system, and 0.6 keeps none of 0.5's positions. `check-interface-positions` checks nothing in a 0.6 tree, as in a 0.5 one, and a 0.6 release may add an operation to any interface. From 0.7 on the rule applies again, against 0.6's frozen release, unless the positional request has gone by then (section 6).

Amended 2026-12-25 (#2206): the positional request has gone, so the rule ends with it, for good. A release may add an operation to any interface, and `scripts/check-interface-positions` is removed. The index constants stay, as the order of a client's own caps, and nothing outside a program depends on them.

### 6. Taking out the positional request

The positional request can go only when no program that sends it can still be running, and that is later than the next series:

- **Replaced servers are rebuilt** at each update (ADR 0031, section 5), so from 0.6's update on they bind.
- **`exec` and the command registry aren't replaceable** (ADR 0032, section 2). A system installed with 0.5 keeps its 0.5 `exec` through every later update, and that `exec` opens `store`'s regions by position. Transient commands are started from the installed images each time, so they are as new as the last update, but these two are not.

So:

- **0.6** declares members and binds, and its clients fall back to positions for servers that nothing declared. Its servers answer positional requests, for 0.5.N's programs.
- **Servers keep answering positional requests,** and section 5 keeps applying, until no process built before 0.6 can be running: once `exec` and the registry are replaceable, which ADR 0031 section 7 already allows a release to make them, or once a series updates only from installs that started on 0.6 or later. That is decided then, in an amendment.
- **Clients stop falling back** at the same point, for the interfaces in the tree. A program with its own IDL keeps the fallback while one built before this ADR can be running.

Amended 2026-12-24: that point is 0.6. 0.6 updates from no earlier series, so every process on a 0.6 system was built by 0.6 or later, and binds. The servers' answer to the positional request and the clients' fallback can go, for the interfaces in the tree, as a change of its own; a program with its own IDL keeps the fallback while one built before this ADR can be running. Until then, the positional request is still answered, and nothing needs it.

Amended 2026-12-25: that change is #2206, in 0.6. Generated servers, the kernel and every hand-written server and client in the tree have stopped sending and answering the positional request. No program in the tree has IDL of its own that was built before this ADR, so none keeps the fallback.

### 7. Old programs run against new servers on every build

`test-restore-fixture` and `test-update-fixture` run on every build against the bridge release's fixture, as well as against the series' own once it exists, rather than passing with a note until the series' first release candidate. That is the only test in which programs built by an earlier release call this build's servers, and it is the one that found #1982. Until 0.5.N is chosen it uses 0.5.0's fixture, once 0.5.0 is released (#1953).

Amended 2026-12-24: 0.6 has no bridge release, so in 0.6 these tests run against 0.6's own fixture, from 0.6.0-rc1, as within any series. From 0.7 on they run against the bridge release's fixture as well.

## Consequences

- **Opening an interface no longer depends on positions** for any client built from now on. Inheritance, the order of declarations and operations added in later releases stop mattering.
- **One implementation.** Binding is in the kernel, and declaring members is in generated code, so no server writes its own interface handler any more, and a hand-written one can't get positions wrong.
- **Opening is cheaper.** An interface of n operations takes ⌈n/4⌉ system calls instead of ⌈n/4⌉ round trips to its server.
- **Servers keep fewer caps.** The kernel makes bound caps, so a server needn't keep a cap for each endpoint and identifier (`Rose.Server.Set_Instance_Cap`) to hand out. Whether it still keeps them, for `Remove_Instance`, is for the implementation.
- **The kernel's tables grow.** A process that serves interfaces has one more page in the kernel heap and in each checkpoint, and the kernel's table version goes to 19. `restore` reads 0.5.N's version 16 and 0.6's development versions 17 and 18, which have no member pages, and builds them from the tree's table (section 2).
- **No new cap for clients.** Binding is an operation on the interface cap, through a value of the cap-operation field that nothing used, so the invocation ABI and every older program are unchanged. The field then has all four of its values in use: a later operation of the same kind needs a new design for it.
- **Revocation follows the interface cap.** A bound cap shares the interface cap's derivation record, which is what a holder would expect, and costs nothing.
- **Positions stay for a long time.** Section 5 applies until no process built before 0.6 can be running (section 6), so for longer than one series: a release can't add an operation to an interface with children. `scripts/check-interface-positions` enforces it in every build (#1984).

  Amended 2026-12-25: positions went in 0.6 (#2206). No request names an operation or an ancestor by position, and a release may add an operation to any interface.

## Alternatives considered

- **The server answers binding requests** in `Rose.Server`, at a reserved endpoint that every server process has. No kernel change, and the server can refuse an identifier it doesn't own. But each bind is a round trip, at three ids a call (the eight words carry a selector as well), a busy server delays every client that opens one of its interfaces, and every server has to get it right. A hand-written server that answers by hand is the kind of copy that broke here.
- **A per-interface binding request generated by idle** (the first plan for #1982): the generated server handler accepts endpoint ids as well as positions. It fixes new clients the same way, but it is written once for each interface and once more for each hand-written server and the kernel, which is the duplication that lets one of them get positions wrong.
- **Keeping positions stable instead** (a frozen position list per interface, new operations always appended at the end of each list, inherited ones included). It works for old and new clients alike and needs no kernel change, but it keeps the protocol positional for good, and every interface carries a history of its declarations.
- **Binding on a new meta cap,** as this ADR first said. The kernel path is the same, but the meta cap is a cap like any other: every program that opens an interface would have to be given it, by a role in its signature or in init's fixed lists, and a program built without it could only open by position.
- **A meta cap of its own for `Declare_Members`,** given wherever the `Create_Endpoint` cap is given, as this ADR first said. Every boot module names its caps by slot, so a role that granted two caps would move the slots after it in each one; it would have needed a new role in every program's cap requests, its signature and `Rose.System_Calls.Use_Capabilities`, a new cap in init's fixed lists, and a program without it could never declare. Both caps would carry the same right (#2021).
- **A new invocation flag for `Bind`.** The flags fill bits 0 to 16, and the counts and `Error` the rest of the control word (#994), so a new flag moves them. That changes `mp.s` and the record that every program built before it sends.
- **A reserved first data word** on an interface cap, which the kernel answers itself when the endpoint has members. It needs no new cap, but it is a convention inside the server's own protocol, and it takes a word from the request: three ids a call on i686, not four.
- **A version handshake:** the client sends its interface's version, and the server answers as that version did. It needs every server to keep every older layout, or adapters for them, which is far more than a set of endpoint ids. Endpoint ids already identify each operation exactly.

## Open questions

- **Per-object revocation.** Whether servers that drop an object's caps through `Remove_Instance` need anything more once the kernel makes bound caps for them.
- **Programs with their own IDL.** Whether their builds should put their interfaces in a table that `restore` can read too, so that old ones can be bound as the tree's are.
- **Making `exec` and the registry replaceable,** which ends the positional request sooner (section 6). That has its own costs, and is for another issue.

## Steps

1. #1984: `Get_Pages` folds into `Get`, so that `Storage.Region` has 0.5's positions again, and the build checks every position against the release that the series updates from (section 5).
2. #2021, kernel: member pages, `Declare_Members` on the `Create_Endpoint` cap, `Bind` as the fourth value of the cap-operation field, binding for the interfaces the kernel serves, and kernel table version 19 with the member page in checkpoints. `restore` reads versions 16 to 18 as before, with no member pages.
3. #2022, idle: generated servers declare each interface's members when they register its endpoints; generated clients bind, with the positional fallback, and a function to ask whether an operation is there. The table of every interface's members for `restore`.
4. #2023, `restore`: builds member pages for records before version 19 from that table (section 2).
5. The fixture tests run against the bridge release's fixture on every build (section 7), with #1953. Dropped for 0.6, which has no bridge release (section 7, as amended 2026-12-24).
6. ADR 0031 sections 2 and 7 amended, as this ADR says, and the book's chapter on interfaces.