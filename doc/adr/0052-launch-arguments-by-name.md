# 52. Launch arguments by name

- **Status:** Proposed
- **Date:** 2026-12-01
- **Related:** #1324 (the implementation), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed commands, and the launch call), #234 (launch calls in parts), blancolioni/idle#2 (argument places), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), [ADR 0031](0031-updating-an-installation.md) (updating an installation), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0051](0051-display-configuration.md) (display configuration, which needs a new petal argument)

## Context

A command is launched with one call to its command endpoint (ADR 0002). Everything in the call is placed by position (`Rose.Command_Line.Launch`):

- **caps:** the members of the command's roles, in role order, then its cap arguments;
- **data words:** its scalar arguments, in declaration order;
- **the buffer:** its string arguments, in declaration order.

The IDL compiler gives each argument its place (idle#2). The receiver keeps at most 16 caps, `Max_Argument_Caps`, and drops any more without an error.

Petal now has exactly 16 caps: the three standard streams, twelve more roles, and `User`. Three things follow from that:

- **Petal can't take anything new.** A 17th cap would be dropped, with no error. A new role would also move `User`, so every launcher of petal would have to change with it.
- **Positions are frozen in persistent launchers.** The supervisor and the console launch petal, through `window-terminal` and `session`, and an update doesn't replace them (ADR 0031). A launcher sends what its own build placed, so a command that a persistent process launches can never change its signature.
- **This has already shaped decisions.** ADR 0050 rejected a `Library_Directory` role for this reason alone, and gave the library a second path through `//system`. The comment at the top of petal's IDL warns that it and the supervisor must change together. ADR 0051 needs petal to take a startup script.

0.5.0 is a fresh install: no system is updated to it from 0.4 (ADR 0031, as amended by PR #1303). That makes it the one time the protocol can change for every launcher at once.

## Decision

### 1. A launch says what it sends

- **Every launch call carries a manifest.** This is the first item in its buffer. It gives the name of each cap, each data word and each string that the call sends, in the order they are sent.
- **The receiver binds by name.** The main that the IDL compiler generates finds each of its declared caps and arguments in the manifest. Where they are in the call doesn't matter.
- **The values are sent as they are today:**
  - caps go in parts of four (#234);
  - scalars go in data words;
  - strings go as buffer items, after the manifest.

  Only the meaning of each position changes. It comes from the manifest, not from the receiver's own declaration order.
- **The manifest is text, a line for each value** (`Rose.Launch_Manifests`): a letter for its kind, a space and its name. `c` is a cap, `w` a data word, `s` a buffer item, and `l` a list, which is a data word holding the number of its strings, and that many buffer items. Caps, words and items are each counted in the order of the lines that name them, so the lines of one kind are in the order sent, and the order between kinds means nothing.

### 2. Names

- **A role's cap is named by the full name of its role,** such as `Screens.Window_Service`, or `Streams.Standard_Output` for a member of `Streams.Standard_IO`. A role that isn't made of other roles has one cap, named after the role, so its name is enough: no role has a cap of another name. (The draft of this ADR named the role and the member, such as `Screens.Window_Service.Window_Opener`; that form is kept for a role member named otherwise, if there is ever one.)
- **An argument is named by its own name,** such as `User` or `Standard_Library`, and its selector word, which says which interface of a list its cap is (ADR 0012, section 6), by the name and `'Selector`, such as `Input'Selector`, which no Ada name can be.
- **Names are compared as Ada compares identifiers,** without regard to case.

### 3. Missing, unknown and repeated names

- **A cap that isn't sent is the null cap.** Petal already sends the null cap for a role it can't bind, and the command copes.
- **An argument that isn't sent takes its default.** If it has none, the launch fails with a message naming the argument, such as "missing argument User", and the command doesn't start.
- **Every argument of a replaceable server has a default.** An updater launches a new version with `Previous` alone, and the new version takes what it isn't sent from the old one (#901, ADR 0032). So an argument with none takes the null cap, `""`, zero or `False`, and `Rose.Replacement.Arguments` replaces a null cap with the old version's.
- **An unknown name is ignored.** If it is a cap, the receiver deletes it. This is how a newer launcher can launch an older command.
- **A repeated name fails the launch.**

### 4. No fixed limit of 16

- **The receiver's table of caps is sized from the command's signature,** not from a constant shared by every command. The library has a limit of 64 caps for a call, on both sides.
- **A call with more caps than that fails** with a message. Nothing is dropped without one.
- **The kernel's four caps per invocation are unchanged.** A large call comes in parts, as now (#234).

### 5. The rules for changing a signature

With launches by name, a command's names are its interface. Any launcher, from any version, still reaches the arguments it knows.

- **Adding a role or an argument is always allowed,** anywhere in the declaration. An older launcher doesn't send it, so a new argument needs a default, and a new role must cope with a null cap.
- **Reordering is allowed.** The order means nothing to a launch.
- **Retiring is allowed.** A retired name is never used again for something else.
- **Renaming and retyping aren't allowed.** Each is a retirement plus an addition under a new name, as with interfaces (ADR 0031, section 2).
- **A required argument can't be added to a command that a persistent process launches.** The older launcher would make the launch fail. A default makes the addition safe.

### 6. Every launcher builds the manifest

- **The clients that the IDL compiler generates build it,** as the console's `Trellis_Client.Call` and `session`'s `Petal_Client.Call` already use them.
- **Petal builds it from the command's signature,** as it already binds roles from the metadata (`Rose.Command_Signatures`). The metadata gains each role member's name, in a line `member <name> <cap index>` after the member's `stream`, `system` or `cap` line.
- **The supervisor stops sending caps by hand.** `Run_Session` calls the generated `Petal_Client.Call`, and the comment in petal's IDL about the order goes.
- **A program with no generated client names what it sends with `Rose.Launch_Calls`:** a boot server such as `init` or `restore`, which builds its calls by hand, or a test.

## Implementation

The work is #1324.

1. **idle:** the generated client builds the manifest, and the generated main binds by name, with defaults and the "missing argument" failure. The metadata gives role member names.
2. **Rose:**
   - the manifest in `Rose.Command_Line.Launch` and `Launch_Client`, with a limit of 64 caps;
   - petal's launch of commands;
   - the supervisor's `Run_Session`.
   This lands with the idle change, in the order that the two repositories need (Rose's CI builds idle main).
3. **Tests:**
   - host tests that bind a manifest with names missing, unknown, repeated and out of order;
   - a boot test in which a launcher sends a name that the command doesn't declare.
4. **Docs:** ADR 0002's description of the launch call, the book's chapter on building programs, and the comment in `Rose.Command_Line.Launch`.

## Consequences

- **Petal can grow.** ADR 0051's startup script is the first new argument, and a launcher that doesn't know about it still works.
- **A persistent launcher keeps working with newer commands.** An update can change the signature of `petal`, `session`, `window-terminal` or `trellis` by the rules in section 5.
- **Every program is rebuilt, and 0.4 programs can't be launched by 0.5 launchers.** This is acceptable only because 0.5.0 is a fresh install.
- **The buffer carries the manifest.** Petal's 16 names take about 500 of the buffer's 4096 bytes, which leaves less room for string arguments.
- **Each launch does a little more work:** the receiver looks up each name once.
- **A wrong launch becomes visible.** A missing required argument is a message, where today a cap in the wrong place turns up later as a confusing failure.

## Alternatives considered

- **Append-only positions.** New roles and arguments would always go last, and a short call would leave the rest null. This doesn't remove the limit of 16, and petal is already at it. Roles come before arguments, so a new role would still move every argument. It would also be a rule enforced only by review.
- **A session object.** Petal would get one cap, whose functions return each service, and new services would be new functions. The supervisor waits in its call to petal while the session runs, so it can't serve that object. Another server would have to hold every session's caps.
- **A cap set** that the launcher fills by name and passes as one cap. This would need a kernel object or a server for every launch, to do what the call can already carry.
- **Numeric keys,** such as hashes like those in `endpoint-ids.txt`. They are smaller than names, but they need a registry, and a manifest of names can be read in a trace.
- **Grouping petal's roles,** such as one `Session` role for the clock, the timer, the rights and the network. It would free some slots now, but the next addition would meet the same wall.

## Open questions

- **Checking signatures in CI.** A script could compare the signatures of commands that persistent processes launch against the last release, and fail on a rename, a retype or a required addition (section 5).
