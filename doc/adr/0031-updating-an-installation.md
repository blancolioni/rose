# 31. Updating an installation

- **Status:** Accepted
- **Date:** 2026-11-09
- **Amended by:** #875, where a retired program image is freed once no process runs it (section 4)
- **Related:** #738 (this decision), #375 (checkpoint format version and boot server updates), #737 (restore test from the 0.4.0 image), #736 (endpoint ids), #460 (the command registry), #413 (the install media boots hd0), #824 (replacing a running persistent process), #825 (cap sets), #829 (installing the commands again), [ADR 0008](0008-install-boot-and-pager-path.md) (install boot and pager path, whose open question on updating the pager path this answers), [ADR 0014](0014-banks.md) (banks), [ADR 0015](0015-process-ownership.md) (process ownership), [ADR 0021](0021-privilege.md) (privilege), [ADR 0026](0026-commands-commit-their-own-versions.md) (commands commit their own versions), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), #890 (updating across a release series)
- **Amended by:** #1138, where the 0.4 series freezes its interfaces at 0.4.1, not 0.4.0 (section 8)
- **Amended by:** #890, where 0.5.0 takes no update from 0.4 (section 7)
- **Amended by:** #1904, where an update replaces `trellis` too (section 5)
- **Amended by:** #1929, where a series is released first as release candidates, and freezes at the first (sections 2 and 9)
- **Amended by:** 2026-12-24, where 0.6.0 takes no update from 0.5, the 0.5 series is experimental, and bridge releases start with 0.6 (section 7)
- **Amended by:** [ADR 0075](0075-binding-operations-by-endpoint-id.md), where an operation whose behaviour changes under the same name and parameters is a new operation, and the old one is retired (section 2)

## Context

The only way to get a new release of Rose onto a disk today is to install it again, which loses the checkpoint: every file, user and session. 0.4.0 promises that a checkpoint made by 0.4.0 restores on every later 0.4.x, so 0.4.x needs a way to put a new build on a disk that keeps its checkpoint.

An installed system has three layers, and a new build reaches each one differently.

1. **The boot set.** GRUB loads the kernel and the boot modules from the boot partition, `rose-boot`, on every boot (`boot/hd0/grub.cfg`). None of them is saved in a checkpoint, so a new boot set takes effect at the next boot. It has to read the old checkpoint, though.
   - **Table formats.** The kernel's, `mem`'s and `store`'s tables in a log entry each have a version, and so does the log header (`Log_Version`). `restore` already refuses an entry whose table version it doesn't know (`Restore.Checkpoint_Log`, "unknown kernel tables version").
   - **Endpoint ids.** Persistent processes hold caps to boot modules, and a cap's endpoint id comes from the IDL (#736). A boot module that changes an interface gives the persistent processes that call it caps that no longer match. Nothing checks this at restore time.
   - **How it gets there.** The boot partition is written only by an install (`restore-install` writes GRUB and the boot set to hd0, #322). Nothing writes it on a disk that has a checkpoint.
2. **Installed programs.** `Exec.Install` copies a program's image into a region that `exec` owns, and returns a launch cap (`Exec.Library.Install`). The installer adds each command's launch cap to the command registry (`Map.Add`, #460), where petal finds it (`Commands.Find`). So a program's code is in the checkpoint, in `exec`'s region, and not in a file. A command gets fresh code only if it is installed again, and the registry is given the new launch cap.
3. **Persistent processes.** `exec`, `file`, `directory`, the drivers, `auth`, the user server and every running session were launched once and are restored, never relaunched (ADR 0008). Both their code and their state are in the checkpoint. A new build doesn't reach them at all.

The boot partition is a 16 MiB FAT file system. The boot set, the kernel and 14 modules, takes about 3.6 MB, and 8.9 MB is free, so a second boot set fits.

There is no network, so a new build arrives on its install media.

## Decision

### 1. An update boot, from the install media

The install media gets a third GRUB entry, **Update Rose**, next to its default entry, which boots hd0's own menu (#413), and **Install Rose**. It loads the install media's own kernel and boot modules: the *new* boot set, in its install variant, with `isofs`. Then:

1. **It restores hd0's checkpoint with the new boot set.** If the checkpoint isn't compatible (section 2), `restore` refuses, says why, and stops. Nothing has been written to hd0, and booting without the install media boots the old set as before.
2. **It writes the new boot set to hd0** (section 3), only after the restore has succeeded.
3. **It updates the installed programs** (section 4).
4. **It replaces the persistent processes that can be replaced** (section 5).
5. **It takes a checkpoint and restarts from hd0,** as an install does.

The update boot is the only thing that writes to an installed disk's boot partition, as the install boot is the only thing that writes to an empty disk.

Restoring with the new set before writing it tests the new set against this disk's own checkpoint, so a set that would refuse the checkpoint never reaches the disk.

### 2. What a checkpoint must match

A boot set can restore a checkpoint if two things match.

- **Table formats.** The table versions in the log entry, as now. A new table format in 0.4.x needs `restore` to read the old one as well, or the release can't be a 0.4.x.
- **Interfaces.** Each log entry records an **interface level**: the release series, such as 0.4, and the number of lines in `interfaces/endpoint-ids.txt` when the boot set was built. A boot set restores an entry of the same series whose level is no higher than its own.

For the level to mean anything, `endpoint-ids.txt` is **append-only within a series**. Once a series freezes, at its first release candidate, X.Y.0-rc1 (section 9), or at 0.4.1 for 0.4 (section 8), `make check-endpoint-ids` also compares the file with the one at the frozen release's tag, and fails if any line of it has changed or gone. A later 0.4.x can add interfaces and operations, and can't change or remove one. Changing one waits for 0.5.0, which starts a new series (section 7).

**An operation's behaviour goes with its endpoint id.** Amended by [ADR 0075](0075-binding-operations-by-endpoint-id.md). A client reaches an operation by its endpoint id, a hash of its name and parameters (#736), and since ADR 0075 it binds by that id alone, so a call must do in each later release what it did in the release the client was built with. A new parameter, or a changed one, already gives a new id. A change of behaviour under the same name and parameters doesn't, so it is made as a new operation, with a new name, and the old one is retired, as below. This was already the practice.

**An interface or operation that is no longer wanted is retired, not removed.** A restored process may still call it, so it can't go away within the series:

- **Servers go on answering it,** as they did. A server can answer it through the operation that replaces it, but a call that worked in 0.4.1 still works.
- **New code avoids it.** A new server doesn't implement a retired interface unless a client from the series needs it, and a new client doesn't call it.
- **The IDL marks it,** with a comment on the line before the operation or interface: `--  Retired in 0.4.N (#issue): use X instead.` Its line stays in `endpoint-ids.txt`.
- **Removing it waits for the next series,** and then only if no process carried over from this series calls it (section 7).

This isn't the retired program image of section 4, whose launch caps launch the newest version. A retired operation still works.

A refused restore prints both sides, such as `checkpoint: interfaces 0.4 level 213; this boot set: 0.5 level 190`, and the boot stops as when there is no checkpoint.

This is #375's point 1 and point 2. Section 7 says how a new series takes over a checkpoint from the one before.

### 3. Two boot sets on the boot partition

The boot partition holds two boot sets, in `/boot/a` and `/boot/b`, and `/boot/grub/grub.cfg` loads the current one by default.

- **Writing.** The update boot writes the new set into the slot that isn't current, writes `grub.cfg` again, and only then makes the new slot current. A failure before the menu is written leaves the old set in charge.
- **The menu.** It has the current set's entries, as now, and a **Previous: Rose X.Y.Z** entry for the other slot. If the new set boots but something goes wrong later, the previous one still restores, because the checkpoint it last wrote has an interface level that it accepts. A checkpoint written by the new set may not be accepted by the old one if the new set added interfaces. Then the previous entry refuses, and says so.
- **Partition servers.** The update boot uses the boot partition's partition server (object id 20), which today only the install boot launches.

### 4. Updating installed programs

The update boot installs every program on the install media again, as the install boot does, with one difference: the programs that are restored are left running.

- **Commands.** For each command, the updater calls `Exec.Update` with the new image and the command's name, and replaces the registry's entry with `Map.Add`, which replaces a name that is already there. Petal finds the new launch cap at the next `Commands.Find`, so the next run of the command has the new code. A command that is running finishes with its old code.
- **Unchanged programs.** `Exec.Update` compares the new image, page for page, with the installed program of that name. If they are the same, it gives back the pages it wrote and returns the installed program's launch cap, so an update that changes nothing doesn't grow `exec`'s region. The comparison is by name, in `exec`, because a server can't tell which of its own objects a cap passed to it names.
- **Installed capabilities.** A command with installed arguments (ADR 0029) is given them again, resolved from its install manifest as the installer does. A cap's number says nothing about what it names, so a program with install caps always counts as changed.

  Amended by #1094. The updater gives no install caps: the new version takes the installed version's, which move to it in `exec`, so that a driver's new version has the device caps and the wiring it was installed with. An image that hasn't changed then counts as unchanged. A new version can't have caps that its install didn't, so a new version of a driver keeps its manifest's caps, in their slots, and a fix that needs another cap waits for a new install. Granting a new version's caps again from its manifest is #1742.
- **Launched commands.** Amended by #1094. A program that the install launches as a persistent process, rather than saving as a command, is installed again only if it is a command (`is_command` in the install list), and only if a restored process runs it, so that section 5 can replace it. It isn't added to the registry.
- **The old image is retired, not freed.** A program's read-only segments, its code included, are mapped from `exec`'s region and shared by every process running it, and `exec` doesn't know which processes those are. So `Exec.Update` retires the old version, and its pages stay. Freeing them waits until banks can show that nothing maps them (ADR 0014).

  Amended by #875. Exec registers each process that it launches as a dependent of the process's own bank (ADR 0015), which `Starting_Process.Bank` gives it, and registers them again when it is restored. When the last process running a retired version ends, exec frees the version's pages, and a later image can use them.
- **A retired version's launch caps launch the newest version** (#902). Some persistent processes keep a launch cap rather than finding the command each time: every directory holds `file`'s and `directory`'s, to create what is in it. Exec records the version that replaced each retired one, and a launch, a command launch or a metadata request through the old version's cap goes to the newest. Within a series a command's arguments only grow (section 2), so the launch call of a caller that knew the old version is one the new version takes.
- **`file` and `directory` are installed again too.** New files and subdirectories start with the new code. The running ones get it when they are replaced (section 5, ADR 0032).
- **Where it runs.** The updater is `restore-install`'s installer, which has the install media. It runs on the update boot only, once the restored processes are running, and isn't a persistent process. Init waits for it before taking the checkpoint that it restarts into.
- **How it reaches `exec` and the registry.** Nothing on the update boot holds a cap to them: init held `Exec.Install` and `Map.Add` on the install boot, and exits. So the kernel gives restore-install, and nothing else, a cap that makes an endpoint cap to a restored process for an endpoint it has registered. The updater finds `exec` and the registry by the interface endpoints they answer, `Exec` and `Map`, which are unique (section 2), with identifier 0, which names a server's first object. An `exec` installed before `Exec.Update` existed has no cap for it, and then the commands are left as they are.

### 5. Replacing persistent processes

A persistent process is replaced with its new version only if its server implements `Replaceable` (#824), which is part of 0.4.0. Otherwise it keeps the code it was installed with.

- **Replaceable.** The old version exports its state, with the caps it holds in a cap set (#825), and the new version reads it at launch. The kernel then moves the old process's object ids to the new one, so clients keep their caps, and the old process ends. If the new version refuses the state, it ends, and the old one carries on. #824 has the design, and its own ADR decides the details.
- **Which ones.** The long-lived servers whose state can be handed over, such as `file`, `directory`, `auth` and the user server, and drivers whose devices can be. Amended by #1094: from 0.5.0, the screen driver, `surface-console`, `vga-console`, `ps2`, `clock`, `input`, `dns`, `virtio_net`, `net`, `null_stream`, `observe`, `http` and `window-terminal` are, and the other persistent processes follow them. Amended by #1904: `trellis` is too, since an update reads a command's metadata up to 16 KB, and trellis's is about 11 KB. A console's handover moves a client's pending `Read_Key`, and since #878 a pending `Read` too, whose buffer the kernel moves to the new version. A `window-terminal` is replaced with its session running: the session's bank, below the terminal's, moves to the new version, and its `Read` with it.
- **Which ones not.**
  - `exec`, which launches the new versions.
  - The command registry, which the updater uses.
  - Amended by #1094: `caps`, the cap set server, which serves the sets that a handover moves caps in. These three are 0.5.0's known limits: they keep the code they were installed with until a new install, and the release notes say so. Making them replaceable is an addition, which a 0.5.x can make (section 7).
  - Drivers whose devices can't be handed over safely.
  - Running sessions, which are simpler to end and start again: the next login gets the new petal (section 4).
- **The order.** The updater replaces servers one at a time, each after the programs are installed again, so that a new version can rely on the new commands. A server that fails to take over leaves the old one running, and the updater reports it and goes on.

The release notes of each 0.4.x say which fixes are in servers that aren't replaceable, and so need a new install to take effect.

The promise of section 2 still holds. A replaced server answers the same endpoint ids as the one it replaces, because a new version within a series only adds to the interfaces. The persistent processes of a 0.4.1 checkpoint call the boot modules and the replaced servers through the 0.4.1 interfaces, and every 0.4.x still answers them.

### 6. Testing

The restore test from the frozen release's image (#737) checks section 2 on every build. The image is a disk that the release where the series froze (its first release candidate, section 9, or 0.4.1 for 0.4, section 8) installed and used, made by `scripts/make-restore-fixture` and uploaded to that release; `scripts/test-restore-fixture` writes the build's boot set onto a copy, restores it, and runs the self tests. A second test runs an update boot on the same image with the current install media, and checks:

- that hd0 then boots the new set;
- that a command reports the new version;
- that a replaced server, such as `file`, reports the new version, and the files opened before the update still work;
- that **Previous** still boots the image's release.

### 7. Updating to a new series

Amended by #890. **0.4 has no bridge release.** 0.5.0 doesn't update a 0.4 disk, so moving from 0.4 to 0.5 is a fresh install. 0.4 was the first series with a stable checkpoint, and 0.5 changes how persistent processes hand caps to each other: for example, the supervisor sends petal a new layout (#1280). Keeping 0.4.N's layouts and endpoint ids working would hold those changes back. 0.5.0's `restore` refuses a 0.4 entry by its series (section 2), and the release notes of 0.5.0 say that a 0.4 installation needs a new install. Bridge releases were to start with 0.5.

Amended 2026-12-24. **0.5 has no bridge release either.** 0.6.0 doesn't update a 0.5 disk, so moving from 0.5 to 0.6 is a fresh install, and the 0.5 series is experimental: the release notes of every 0.5.x say that its installations don't carry over to 0.6. Keeping 0.5.N's interface positions, endpoint ids, table formats and saved states working in 0.6 would hold back changes that 0.6 needs, such as adding an operation to an interface that other interfaces inherit (ADR 0075, section 5), and no installation depends on 0.5 yet. 0.6.0's `restore` refuses a 0.5 entry by its series (section 2), and the release notes of 0.6.0 say that a 0.5 installation needs a new install. Bridge releases start with 0.6: 0.7.0 updates from 0.6.N. The rest of this section applies from then on, one series later than its examples say: where it names 0.5.N and 0.6.0, read 0.6.N and 0.7.0.

A new series updates a disk from one release of the series before it, its **bridge release**, and from no other. 0.6.0 updates a disk that 0.5.N wrote. A disk on an earlier 0.5.x is updated to 0.5.N first, with 0.5.N's install media, and then to 0.6.0. A disk on a later 0.5.x is refused.

N is chosen when 0.6 starts, and is normally the last 0.5.x. The release notes of 0.6.0 name it.

The update boot is the one of section 1. A new series doesn't need a separate mechanism, because it keeps its promises to the series before it in the same way as a release within a series, but only to one release.

- **Table formats.** 0.6.0's `restore` reads 0.5.N's tables as well as its own, and converts them as it loads them. The checkpoint the update boot takes (section 1, step 5) is in 0.6's formats, so a later 0.6.y needn't read 0.5's. A change that can't be converted as it loads, such as a new log layout on disk, is converted by the update boot before the restore. That is still a conversion from one known format.
- **Interfaces.** 0.6.0 accepts a log entry of series 0.5 only at 0.5.N's interface level. Any other entry is refused, and the message says what to do: `checkpoint: interfaces 0.5 level 198; this boot set updates from 0.5 level 213 (0.5.7): update to 0.5.7 first`.
- **Endpoint ids.** The persistent processes that the update boot doesn't replace (section 5) still call through 0.5.N's interfaces. So 0.6.0 keeps every endpoint id of 0.5.N that one of them can call, including the retired ones (section 2), and answers it as 0.5.N did. A rename, such as ADR 0034's, pins the old id. The other ids of 0.5.N may change or go. `check-endpoint-ids` compares 0.6's list with 0.5.N's as well as with 0.6.0's, and the ids that 0.6 drops are listed in the tree, each with the reason it is safe.
- **Replaceable servers.** The update boot replaces them as in section 5. The new version reads the state its 0.5.N predecessor saved (ADR 0032, section 2), so each such server's reader for 0.5.N's format stays in 0.6.0. Later 0.6.y releases read only what 0.6.0 saved.
- **Processes that can't be replaced.** They are what keeps the 0.5.N interfaces in 0.6. A 0.5.x before N can shrink that set by making `exec` or the registry replaceable. That is an addition, so a 0.5.x can make it.

Nothing in this section is needed in 0.5.0 beyond what sections 2 and 5 already require: the interface level in each log entry, and `Replaceable` and `Saveable` in the servers that hold state. Anything else 0.6 needs from 0.5 can be added by a 0.5.x up to N.

**Testing.** The tests of section 6 run for 0.6.0 against 0.5.N's image as well. `scripts/make-restore-fixture` makes an image from 0.5.N, which is uploaded to the 0.5.N release, and 0.6.0's update boot is run on it.

### 8. The 0.4 series freezes at 0.4.1

Amended by #1138. 0.4.0 is a first draft of the 0.4 interfaces, and the series freezes at 0.4.1.

- **0.4.1 can change or remove** interfaces and operations that 0.4.0 shipped, as well as add them. From `v0.4.1` on, section 2 applies: `endpoint-ids.txt` is append-only, and an interface that is no longer wanted is retired.
- **The restore promise moves with the freeze.** A checkpoint holds endpoint ids, so a checkpoint made by 0.4.0 isn't promised to restore on 0.4.1 or later, and an update boot from 0.4.0 isn't promised to keep it. A checkpoint made by 0.4.1 restores on every later 0.4.x.
- **0.4.1 refuses 0.4.0's checkpoints.** The interface level can't tell them apart from 0.4.1's, since 0.4.1 may have as many endpoint ids as 0.4.0 or more, so 0.4.1 writes kernel tables version 14 with the same layout, and `restore` refuses version 13 with a message that names 0.4.0. An update boot from 0.4.0 stops there, as for any refused checkpoint, and the disk needs a new install.
- **The tests use 0.4.1's image.** The fixture of section 6 is made from 0.4.1 and uploaded to its release. `scripts/frozen-release` names the release where a series froze, and `check-endpoint-ids`, `test-restore-fixture` and `test-update-fixture` use it.
- **Later series freeze at their first release candidate,** X.Y.0-rc1 (section 9). This is a one-off for 0.4.

### 9. Release candidates

Amended by #1929. From 0.5 on, a series is released first as release candidates, and it freezes at the first of them, so that the people who try a candidate keep their installations.

- **Versions.** The first candidate of X.Y.0 is X.Y.0-rc1, tagged `vX.Y.0-rc1`. Between candidates the branch reports the next one with `-dev`, such as `0.5.0-rc2-dev`. X.Y.0 is the last candidate with only its version changed.
- **The series freezes at rc1.** Section 2 applies from `vX.Y.0-rc1`: `endpoint-ids.txt` is append-only, a new table format needs `restore` to read rc1's as well, and a fix that would change an interface adds or retires one instead. So a checkpoint made by rc1 restores on every later candidate, on X.Y.0 and on every X.Y.z, and the update boot keeps it.
- **The tests use rc1's image.** `scripts/frozen-release` names X.Y.0-rc1. The fixture of section 6 is made from rc1's ISO and uploaded to its pre-release on GitHub, and `check-endpoint-ids` compares with its tag.
- **A release branch from rc1.** `release/X.Y` is made at rc1's tag, and main moves to the next series. Fixes land on main first and are cherry-picked onto the branch, where the later candidates and X.Y.0 are tagged, and which then carries the X.Y.z releases. CI runs on pushes to `release/**` as well as to main.
- **Publishing.** Each candidate is a GitHub pre-release with its ISO. `make publish-iso` publishes a version with `-rc` as `rose-rc.iso`, never as `rose.iso`, so the landing page offers it as a release candidate next to the last release until X.Y.0 is out.
- **Both architectures.** From 0.6.0, each candidate and release has an ISO and a fixture for i686 and for x86_64 (ADR 0069, decision 7, #2264), since a checkpoint belongs to one architecture. The i686 ones keep their names: `rose-X.Y.Z.iso` and `rose-X.Y.0-rc1-hd0.qcow2` on GitHub, `rose.iso` and `rose-rc.iso` on the site. The x86_64 ones add `-x86_64` after the version: `rose-X.Y.Z-x86_64.iso` and `rose-X.Y.0-rc1-x86_64-hd0.qcow2`, and `rose-x86_64.iso` and `rose-x86_64-rc.iso` on the site. Each test finds the fixture for its `ARCH`.

## Consequences

- **A 0.4.x release can fix the kernel, the boot modules, the commands and the replaceable servers** without losing the checkpoint.
- **It can't fix a persistent process that isn't replaceable.** A bug in `exec`, the registry, or a driver that can't hand over its device stays until a new install.
- **0.4.0 needs #824 and #825 before it is tagged.** `Replaceable` and the changes to `Cap_Set` are interfaces, and the interfaces freeze with the tag.
- **The interfaces of 0.4.1 are frozen for the rest of the series** (section 8). Additions are allowed, and so is retiring an interface or operation (section 2). `check-endpoint-ids` enforces the rest.
- **Updating needs the install media,** as installing does. A network update can use the same steps once there is a network (ADR 0007), with the media replaced by a downloaded image.
- **The boot partition holds two boot sets,** about 7 MB of its 16 MiB. A much larger boot set needs a larger boot partition, which needs a new install.
- **An update boot is a restore,** so it runs the restore path with a new boot set, which is what #737 tests.
- **From 0.6 on, every series can take over the one before it,** from one release, so an installation can be updated indefinitely, through each bridge release in turn.
- **A new series carries a little of the old one** in its first release: readers for the bridge release's table and state formats, and the endpoint ids that its unreplaced processes call. A later release of the new series drops the readers.
- **A 0.4 installation doesn't carry over to 0.5.** 0.5.0 is a fresh install (section 7), so 0.4 commits to nothing for 0.5.
- **A 0.5 installation doesn't carry over to 0.6 either.** 0.6.0 is a fresh install too (section 7, as amended 2026-12-24), so 0.5 commits to nothing for 0.6, and 0.6 carries nothing of 0.5.

## Alternatives considered

- **Write the new boot set without restoring first.** Simpler, but a set that can't restore the checkpoint reaches the disk, and the user finds out at the next boot. The two slots would recover from that, but there would be no message saying why.
- **An `update` command in the running system,** run with `sudo` after logging in, reading the install media through `isofs`. It would need a persistent process to hold caps to the install media's boot modules, which ADR 0008 avoids, and a privileged role to replace the boot partition. The update boot already has both, and nothing else is running.
- **Commands as files, loaded at each launch.** Updating a command would then be replacing a file in a transaction (ADR 0026). But `exec` copies images into its region for good reasons, a program can't be changed under a running process and the launch cap is the program, and changing that is a larger decision than updating.
- **Promise only that old code runs,** with no way to update. Every 0.4.x would then be a fresh install, and the stable-restore promise of 0.4.0 would have no use.
- **Leave persistent processes to a later series,** updating only the boot set and the commands in 0.4.x. It is less work for 0.4.0, but a bug in `file` or `directory` would need a fresh install for the whole series, and the servers added later, such as networking and the display, would have to retrofit a handover rather than be built with one.
- **One boot set, overwritten in place.** It saves 3.6 MB, and loses the way back if a new set fails after the restore has succeeded.
- **Export and import across a series.** Every persistent server writes its saved state to a file or a partition, and a fresh 0.5 install reads it, rebuilding the caps between servers by name. It needs every persistent server of 0.4.0 to be `Saveable`, decided before the tag, and a second way of rebuilding a system. Handing over during an update boot already reads a predecessor's saved state, and keeps the caps.
- **A converter for every 0.4.x.** A 0.5 tool that rewrites any 0.4 checkpoint: kernel tables, `mem`'s records and endpoint ids. It couples 0.5 to every 0.4 format. Converting from the bridge release only is the same work, done once.
- **A fresh install for each series.** The cheapest, but each series would then lose every installation of the one before, and the stable-restore promise of 0.4 would end with 0.4.
