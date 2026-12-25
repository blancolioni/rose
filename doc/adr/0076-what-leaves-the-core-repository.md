# 76. What leaves the core repository

- **Status:** Accepted
- **Date:** 2026-12-23
- **Related:** #1067 (the user library), #1080 (the RTS's own units), #1636 (CI speed), #1969 (stage and render removed), [ADR 0031](0031-updating-an-installation.md) (interfaces freeze at a release), [ADR 0034](0034-interface-packages.md) (interface packages), [ADR 0063](0063-interpreters.md) (interpreters), [ADR 0073](0073-posix-style-programs.md) (POSIX-style programs), [ADR 0075](0075-binding-operations-by-endpoint-id.md) (binding by endpoint id)

## Context

Rose is one repository: the kernel, boot servers, persistent processes, the run-time systems, the interfaces, about eighty commands, the tests and the book. Five libraries are already outside it, as submodules: HAC, Leander, Skit, Raven and DCF-Ada. So is the idle compiler, in its own repository.

Splitting the repository further would give smaller CI runs per change, separate release cadences, and a test that Rose software can be written outside the tree at all. It would cost atomic changes: many PRs today change the kernel, the interfaces, the RTS and their users together (ADR 0075, the checkpoint tables in #1951, userland tasking in #1068). The Rose–idle pair already shows that cost: changes that span both need PRs merged in a set order.

### What exists today

- **Every userland program builds against two projects:** `rts/user/rose_rts.gpr`, the userland RTS, and `projects/user_library.gpr` (#1067). The second holds the generated interface packages for every interface in `interfaces/`, and every package in `src/library/rose`. Nothing separates what a program may use from what is internal.
- **Each program's project file repeats the build:** compiler switches, `--RTS`, the linker script, `start.o`, configuration pragmas. A change to any of those edits every project file.
- **Adding a program edits the core.** The commands added since September (aragain, delve, kilo, leander, hac, scheme, serve, dial) each touched `src/servers/restore`, and most touched `interfaces/`, `scripts/` and the `Makefile` as well, to install the program and give it its roles.
- **Some programs reach past the library.** dial and label use `Rose.System_Calls` and `Rose.Shared_Regions`; scheme uses `Rose.Server` and `Rose.System_Calls`; serve compiles `Http.Messages` from `src/utilities/http_reader`'s source directory.
- **Released interfaces are already a contract.** After a release, `interfaces/endpoint-ids.txt` is append-only for the series, and an interface can be extended or retired but not renamed or moved (ADR 0031, ADR 0034).

### What the history shows

Since 2026-09-23, every commit that changed one of the candidate programs below also changed something outside it. The outside changes are of three kinds:

1. **Sweeps:** a change to the build or the RTS that edits every program. These are the ARCH variable (`6e8f531b`), userland tasking (`dac60268`), interface groups (`ab5fb7c7`), the user library (`377feaed`), the RTS units (`c7a5b2bd`) and optimisation switches (`12c06f1c`). They are 9 of kilo's 13 commits.
2. **Registration:** installing a new program and giving it roles, in `src/servers/restore`, `interfaces/` and `scripts/`.
3. **Real co-changes:** a feature that needed the core and the program together, such as scheme with the interpreter work (ADR 0063), hac with the roles a delay needs (#363), and dial with timers after a restore (#1378).

Only the third kind is a reason to keep a program in the core. The first two are costs of how programs are built and installed today. Moving a program out now would turn every sweep and every registration into a PR in two repositories.

## Decision

### 1. The core stays one repository

The kernel, the boot code, `src/base`, init and the boot servers, the run-time systems, the interfaces, the persistent processes, petal and the commands that make up the base system stay together, with the tests that boot them. These change together because the checkpoint format, the capability layout and the interfaces are shared by all of them. Restore makes the kernel's and userland's data structures one compatibility unit.

The repository is not split by layer: not the kernel from userland, not the interfaces from their users, and not drivers, servers and utilities from each other. Those directories reflect how things are built, not how they change.

### 2. The SDK is a boundary inside the tree

The *SDK* is what a program outside the core may use:

- the userland RTS (`rose_rts.gpr`);
- the generated client packages of the interfaces in the latest release;
- a listed set of public library packages.

`projects/sdk-units.txt` lists the public library units. Everything else in `user_library.gpr`, `src/base` and `src/library/kernelapi` is internal. The first list, to be settled in the step that adds it:

| Public | Internal |
|---|---|
| `Rose.Words`, `Rose.Objects`, `Rose.Capabilities` | `Rose.System_Calls`, `Rose.Invocation` (raw invocation) |
| `Rose.Clock`, `Rose.Keys`, `Rose.Code_Points`, `Rose.UTF_8`, `Rose.Strings`, `Rose.Texts`, `Rose.Containers` | `Rose.Launch_Manifests`, `Rose.Launch_Calls`, `Rose.Libraries` |
| `Rose.Command_Line`, `Rose.Paths`, `Rose.Line_Editors`, `Rose.Script_Runners` | `Rose.Replacement`, `Rose.Unsaved_Memory`, `Rose.Allocators` |
| `Rose.Lists`, `Rose.Records`, `Rose.Images`, `Rose.Random`, `Rose.Crypto` | `Rose.Configuration`, `Rose.Limits`, `Rose.Trace`, `Rose.Directories` |
| `Rose.Timer_Waits`, `Rose.Kind_Names`, `Rose.Content_Signatures` | the generated `Rose.Core.*` packages of core programs |

A public unit may depend on internal ones; the rule is about what an application names in its own `with` clauses.

`projects/sdk.gpr` is an abstract project that carries the whole userland build: the RTS, the switches, the configuration pragmas, the linker script and `start.o`. An application's project file withs `sdk.gpr` and gives only its sources, its main and its executable name. A sweep then changes `sdk.gpr`, not every application.

### 3. Applications are listed and checked

`projects/applications.txt` lists the programs that keep to the SDK. A new check, `make check-sdk-boundary`, beside `check-interface-positions`, fails if a listed program withs a unit that is neither in its own sources nor in the SDK, or if its project file withs anything but `sdk.gpr`. CI runs it on every PR.

A program joins the list when it passes the check, and stays in its directory: nothing moves. Being listed is what makes moving it later a plain move.

### 4. A program leaves the core repository only when it meets every criterion

1. **Boundary.** It is in `applications.txt` and passes `check-sdk-boundary`.
2. **Released.** It builds, unchanged, against the SDK of the latest release, so it needs no interface or library change that isn't released yet.
3. **Nothing depends on it.** It isn't a boot module, isn't needed to install, log in or restore, and isn't used by `test-boot`, `run_self_tests` or the boot checks.
4. **Installs without editing the core.** Installing it and giving it its roles edits no file in the core repository (step 3 below).
5. **Changes alone.** Over the last three months, at most one in five of its commits needed a change in the core, not counting sweeps.
6. **Tests of its own.** Its tests run in its own CI: host tests, or a boot of a released image with the program installed.

The core never depends on a program that has left. A library the core uses stays a pinned submodule, as HAC and Raven are now. A program that comes to need atomic changes with the core again comes back.

### 5. Candidates

Measured on 2026-12-23 (`origin/main` at `05b2ca02`).

**First: aragain, delve and delve_map, kilo.** These use only `Rose.Clock`, `Rose.Keys` and `Rose.Words` outside their own sources. aragain's Z-machine core and delve_map need nothing from Rose and have host tests. Every outside change in their history was a sweep or a registration. They can meet criteria 1, 3 and 5 now, and 2, 4 and 6 once the steps below are done. delve and delve_map go together.

**Second: leander and hac.** Their libraries are already outside, and their Rose glue is small. But each needed a core change recently: hac the roles for a delay (#363), leander the interpreter interface (ADR 0063), which is still changing. Leander's command could live in the Leander repository. HAC's would need a repository of its own, since HAC upstream isn't Rose's.

**Not yet:**

- **scheme** serves `Commands.Interpreter` through `Rose.Server` and uses `Rose.System_Calls` and `Rose.Signals`. It changes with the interpreter work.
- **serve** runs the live site and shares `Http.Messages` with `http_reader` by source directory. It changes with init, restore and rights.
- **notes, button, label and dial** depend on `Rose.UI` and `Rose.Drawing`, which aren't settled while the display work (project 54) goes on. label and dial also use system calls directly.

**Stay in the core:** petal, login, session, supervisor, auth, lock, user, rights, the file and text commands (`cat`, `list`, `copy`, `mkdir`, `remove`, `rename`, `rmdir`, `touch`, `head`, `tail`, `sort`, `rows`, `kind`, `retype` and others), `ps`, `inspect`, `names`, `pipe`, `terminal`, `prompt`, `script`, `ping`, and every `hold_*`, `*_test` and `*_probe` program and `run_self_tests`. These are the base system and its tests. `stage` is gone, and `render` is going (#1969).

## Consequences

- A sweep touches `sdk.gpr` and the SDK units, not each application. That is worth having even if nothing ever leaves.
- What a program outside the core can do becomes a written list, which a release has to keep, as it keeps the interfaces.
- Programs that reach past the SDK show up in the check, and each such case becomes a decision: make the unit public, give it a public wrapper, or keep the program in the core.
- Until criterion 4 can be met, nothing leaves. The cost of the boundary is paid before any of the benefit of separate repositories.
- An application that leaves needs its own CI against a released image, and pins the release it builds against. Its fixes no longer wait for a Rose release, and Rose changes no longer fix it for free.

## Alternatives considered

- **Split by layer** (kernel, userland, interfaces). Rejected: these change together, and restore makes their data structures one unit.
- **Interfaces in their own repository.** Rejected while 0.x interfaces change in most feature PRs. Every such PR would become two, merged in order.
- **One repository with no boundary.** This is the current state. It keeps atomic changes but never tests that Rose software can be built outside the tree, and every sweep edits every program.
- **Move the first candidates now, as submodules.** Rejected: every sweep and every registration would become a submodule bump plus a core PR, as the Rose–idle pair shows, with nothing gained until the SDK is stable.
- **Alire crates for applications.** This could be how an application outside the core gets the SDK, but it doesn't decide the boundary. It is left for step 4.

## Open questions

- **Serving.** Is serving an interface part of the SDK, with the generated server packages and `Rose.Server`? Interpreters (ADR 0063) and any persistent application need it. Leaving it out keeps the first SDK small but excludes scheme and leander.
- **Display.** Do `Rose.UI` and `Rose.Drawing` join the SDK at once, marked provisional, or only after project 54?
- **A directory for applications.** Should listed applications move to `src/applications/`, so the boundary shows in the tree, or does the list file suffice?
- **C programs.** Should the SDK also cover the C library and headers of ADR 0073, or should C get its own artifact?
- **Both targets.** Does the released SDK carry i686 and x86_64 libraries in one artifact or two?
- **Issues.** Where do issues for an application that has left live: in its own repository, or still in Rose's?

## Steps

1. Add `projects/sdk.gpr` and move every userland program's project file to it. This is a build change only; no unit changes. (#2240)
2. Add `projects/sdk-units.txt`, `projects/applications.txt` and `make check-sdk-boundary`. List the first candidates, and run the check in CI. (#2240)
3. Installing a program without editing the core: a program carries what it needs to be installed and given its roles, and the install list reads it. This needs its own issue, and probably its own ADR, since it changes how restore and init learn about programs. ADR 0077 is that ADR; its packages (#2070) are this step, and aragain is the first program installed from its archive (#2079).
4. A released SDK: `publish-iso` also builds a `rose-sdk` archive from the release tag, holding the RTS, the user library's objects and specs, the public unit list and `sdk.gpr`. A program outside the tree builds against it. (#2241)
5. The first move, aragain or delve, once it meets section 4's criteria. Review this ADR's candidate list then. aragain goes first (#2243); a package built outside the core needs a release signing key (#2242). The steps are tracked in #2244.
