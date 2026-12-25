# 80. Boot servers' endpoints across a restore

- **Status:** Accepted
- **Date:** 2026-12-24
- **Amended by:** #2141, where the kernel logs the counts of section 3 when the first restored process resumes, since only it knows them (sections 3 and 6)
- **Related:** #2141 (this decision), #2169 (pci's 0.5 order), #2126 (ata as a generated server), #372 (boot servers' fixed object ids), [ADR 0004](0004-restore-notification.md) (telling a process it has been restored), [ADR 0023](0023-kernel-capability-table.md) (the kernel capability table), [ADR 0031](0031-updating-an-installation.md) (updating an installation, section 7), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process, section 6), [ADR 0075](0075-binding-operations-by-endpoint-id.md) (binding operations by endpoint id)

## Context

A restored process holds caps to boot servers, and those caps only work if each boot server registers its endpoints in the same order at every boot. Nothing checks that, and #1976 broke it for `pci` (#2141).

### How a cap names an endpoint

An endpoint cap's layout holds the server's object id, the server's identifier for the object, and the endpoint's **index** in the server's table: 8 bits, at most 128 endpoints per process (`Rose.Capabilities.Layout`). The kernel gives each endpoint the next free index when the server registers its id. The endpoint id itself isn't in the cap.

ADR 0032 says that a cap names "the endpoint id" and that a client's caps work "as long as some process answers that object id, endpoint id and identifier". That holds for persistent servers, in two ways:

- **A restore puts a persistent server's table back.** The checkpoint saves each persistent process's endpoint table, and the kernel restores it index for index.
- **A handover rebuilds the new version's table by id** (ADR 0032, section 6). The old version's endpoints keep their indices, and those that only the new version has go in the free ones. So the new version can register in any order.

### Boot servers

Boot servers are different:

- **They aren't saved.** Each boot starts them afresh, and they register their endpoints again.
- **Their object ids are fixed** in `boot.yaml` (#372), so a boot server's pid and the order init starts modules in don't matter.
- **Their indices are the order they register in.** `Rose.Server.Register_Handler` says so in a comment, and asks each server to keep that order.
- **Restored caps go back as they were saved.** The checkpoint saves each cap as its raw 16-byte layout, and `Restore_Process` puts the layout back unchanged.

So a saved cap to a boot server means "that server's Nth endpoint", and it reaches whatever the server registers Nth at the next boot.

### What depends on it

A traced test-boot of main, at one restore from disk, counted the restored processes' endpoint caps to boot servers:

| Boot server | Caps | Most held |
|---|---|---|
| mem | 870 | `Processes.Process` and `Processes.Heap`, about 160 processes each |
| store | 1,487 | `Storage.Bank`, up to 245 caps per endpoint |
| pci | 71 | the device interface and its operations |
| timer | 24 | `Time.Timer` |
| elf, console | 3 and 2 | |
| log | 2 | `Checkpoints.Log_Observer` |

There were no caps to checkpoint, ata, init or the partitions. Every server had already registered each endpoint that a restored cap names when restore put the cap back.

### What broke

- **pci (#2141).** #1976 added `Find_Class` to `Devices.PCI_Bus`, which the generated attach registers before `Devices.PCI_Device`. The device interface and all its operations moved along by one. A restored driver's device cap reached `Find_Class`, and its operation caps each reached the operation before. #2169 fixed it by having pci register 0.5's endpoints first, in 0.5's order.
- **log, within 0.5.** #1998 added `Newer_Log` to `Checkpoints.Log_Reader`, which moved log's `Page_Log` endpoints and everything after them, `Log_Observer` included, between 0.5.0-rc1 and rc2.

Of the fourteen boot modules, the other twelve kept 0.5.0-rc1's order, but only because nothing had added an operation to one of their earlier interfaces.

### Constraints

- **An interface of a boot server can't grow,** except the last one it attaches, without moving the endpoints after it. The rule is unwritten except in a comment, and unchecked.
- **The first update is 0.7 from 0.6.N** (ADR 0031, section 7, as amended 2026-12-24). A 0.7 update boot reads 0.6.N's checkpoint, so whatever a restore needs must be in the checkpoints that 0.6 writes. The decision has to be in 0.6.0.
- **ADR 0075's binding doesn't help here.** A client binds an interface's operations by endpoint id, but it binds through the interface cap, and the interface cap is the index that moved. The kernel can refuse the bind, and did for pci, but it can't find the right endpoint.

## Decision

### 1. A checkpoint saves each boot server's endpoint table

When the kernel writes its tables, it also writes each running boot module's endpoint table: for each registered endpoint, the module's object id, the index and the endpoint id. Processes are boot modules if the kernel started them from a boot module (`Is_Boot_Module`).

- **Where:** in pages of their own, after the derivation records and before the processes. The kernel table header gives their page count and entry count.
- **Format:** an entry is 16 bytes, the object id and index in 32 bits each and the endpoint id in 64, so a page holds 256. Today's boot modules have about 210 endpoints: one page.
- **Limit:** at most the number of boot modules times 128 endpoints. A checkpoint whose tables don't fit fails, as it does now when its other tables don't fit.
- **Version:** this is kernel table version 20.

### 2. Restore gives the tables to the kernel first

Restore reads the boot endpoint pages and hands them to the kernel before the first `Restore_Process`, as it hands over the derivation records (`Restore_Derivations`). The kernel keeps them until `Release_Restore_Holds`.

### 3. The kernel maps each restored cap to a boot server by endpoint id

When `Restore_Process` puts back an endpoint cap whose object id is a boot server's (`Boot_Process_Object_Id`):

1. It looks up the cap's index in that server's saved table, which gives the endpoint id the cap named when it was saved.
2. It finds that endpoint id in the running server's table, and writes that index into the cap. The identifier, the rescinded count and the derivation record stay as they are.
3. If the server isn't running, the saved table doesn't list the index, or the server no longer registers that id, the cap is deleted. A call through it then fails as a call through an empty slot does, instead of reaching another operation. The kernel logs the process, the server and the endpoint id.

The kernel logs how many restored caps to boot servers there were, how many moved and how many were deleted, when the first restored process resumes: for instance `kernel: restored caps to boot servers: 2459; moved 71; deleted 0`. Tests read that line. Amended by #2141: this said restore logs them, but only the kernel knows them.

Only endpoint caps need this:

- **Reply caps** to boot servers are ended by `Resume_Open_Calls` already (ADR 0004).
- **Receive caps** belong to the server, which isn't saved.
- **Process caps** carry no endpoint.

### 4. Older checkpoints restore as before

A version 16 to 19 checkpoint has no boot endpoint pages, and its caps go back as saved. Only 0.6 development builds wrote those versions (0.6.0 takes no update from 0.5), so nothing released depends on their being mapped.

### 5. Boot servers register in any order

The order in which a boot server registers its endpoints stops mattering across a restore. A boot server may add an operation to any of its interfaces, in any position:

- **`Rose.Server.Register_Handler`** loses the ordering rule from its comment.
- **pci goes back to the generated order.** #2169's list of 0.5's endpoints is taken out.
- **#2126 drops its warning** to keep ata's order.
- **#2141's step 3 isn't built.** It would have frozen each boot server's order, and checked it in test-boot.

What a boot server can't do is stop registering an endpoint id that restored processes hold. Their caps are then deleted, as section 3 says. That is ADR 0031's rule for endpoint ids (section 2), and `check-endpoint-ids` keeps checking it.

### 6. Every test-boot moves the boot servers' endpoints

A kernel option, `reverse-boot-endpoints`, makes the kernel give each boot module's endpoints the highest free index instead of the lowest. The hd0 menu's serial-console entry, which the tests boot, passes it; the install media's entries don't.

So the install's checkpoint is taken with boot servers' endpoints in one order, and every boot from disk in test-boot restores it with them in another. test-boot checks the kernel's line from section 3 at the first boot from disk: some caps moved, none was deleted. Every later check in test-boot then runs with remapped caps.

## Consequences

- **Boot servers' interfaces can grow anywhere.** No interface of a boot server is append-only by position, and no list like #2169's is kept.
- **ADR 0032's statement holds for every server.** A cap reaches the endpoint id it named, whether its server was handed over, restored, or started afresh at boot.
- **The checkpoint format changes again,** to version 20, in the series that will be the first to be updated from.
- **Restore does a little more work.** Each cap to a boot server costs a table lookup and a search of at most 128 endpoints: about 2,500 caps today.
- **A cap whose endpoint has gone is deleted, and logged.** Before, it reached whatever the server registered at that index.
- **A boot server that starts after restore can't have its caps mapped.** Today that is only checkpoint, and no restored process holds a cap to it. A cap to such a server would be deleted (section 3).
- **The serial-console entry boots with reversed boot endpoint indices.** That is harmless, since nothing outside a boot depends on them, and it exercises the mapping on every boot from it.

## Alternatives considered

- **Freeze each boot server's order, and check it** (#2141, step 3). A kernel option would log each boot module's endpoints, a file in the tree would list them, and test-boot would fail if one moved. It would make the rule visible, but keep it forever: every boot server's interfaces except its last would be append-only, and lists like #2169's would grow.
- **Save the endpoint id with each cap.** Each saved cap would grow from 20 to 28 bytes, so fewer would fit in a page, and restore's own reading of cap pages (ADR 0075's member sets) would change. The separate table is smaller and touches only the kernel tables.
- **Resolve a cap's endpoint when it is first used.** It would also cover a boot server that starts after restore, but it puts a check in the invocation path, which every call takes.
- **Fixed indices in `boot.yaml`,** as #372 fixed object ids. Every endpoint of every boot server would need an index allocated by hand.
- **Clients ask again.** A client whose bind is refused could ask init for a new cap. Every client of a boot server would need the code, and caps that a process passed on would still be wrong.

## Open questions

- **Whether a server has always registered before restore runs.** The trace showed every endpoint registered in time, and restore is launched after every boot server that restored processes hold caps to. But init doesn't wait for a module to finish registering. If one hadn't, its caps would be deleted. Should init wait, or should the kernel retry such caps when the server registers?
- **The update boot.** It runs the install media's boot servers, with `restore-install` and `isofs`. The saved tables are the disk set's, and the checkpoint the update boot takes saves the install media's tables. That should be right both ways, but it needs a test from a 0.6 fixture.

## Steps

1. The kernel: the boot endpoint pages in `Write_Tables`, their hand-over from restore, the mapping in `Restore_Process`, and kernel table version 20 (`Rose.Checkpoints`).
2. Restore: read the pages, hand them to the kernel, and log the counts.
3. The test: `reverse-boot-endpoints`, the hd0 serial-console entry, and test-boot's check.
4. Take out #2169's list, and the ordering rule in `Rose.Server.Register_Handler`'s comment.
5. The book: the checkpoint's kernel table layout.
6. Close #2141. Update #2126.
