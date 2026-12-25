# 78. USB sticks in `//media`

- **Status:** Accepted
- **Date:** 2026-12-23
- **Amends:** [ADR 0050](0050-the-library-directory.md), section 4 (`library` is no longer the only named directory that the system provides)
- **Related:** #2035 (this decision), #1780 (`usb-storage` and `Storage.Block_Devices`), #1785 (USB), #2029 and #2030 (exact names, petal suggests), [ADR 0035](0035-system-directory-and-special-files.md) (the system directory), [ADR 0036](0036-directory-views.md) (directory views), [ADR 0044](0044-petal-paths-as-uri-references.md) (petal's paths), [ADR 0053](0053-file-and-directory-times.md) (file times), [ADR 0061](0061-observing-files-and-directories.md) (observing files and directories), [ADR 0070](0070-usb-devices.md) (USB), [ADR 0074](0074-zip-archives-as-a-file-kind.md) (zip archives, whose tree this shares), [ADR 0077](0077-installing-packages.md) (the base system and packages)
- **Amended by:** [ADR 0079](0079-time-zones.md), section 7, where a stick's times are read in the system's zone (this ADR's section 4)

## Context

Since #1780, `usb-storage` serves each USB stick as a `Storage.Removable_Block_Array`, and gives them out through `Storage.Block_Devices`. A process registers a signal there, and takes the sticks as they come and go. `usb-storage` never calls it. Only `block_probe`, a test program, registers today, so on an installed system a stick's blocks reach no one.

Most sticks are FAT32, as their makers format them, or FAT16 if they are small. Some old ones are FAT12. #2035 asks for a read-only FAT reader, and for this decision on where a stick's files appear. The questions are:

- which process reads a stick;
- where its files appear to users, and who reaches them;
- how names and times on FAT fit Rose's.

### What exists today

- **The system provides named directories as entries of `system`.** `library` is one: the installer links it into `system`, and petal adds `//library` to its table of named directories when `system` has it (ADR 0050, sections 3 and 4). Every session's petal is given `system`, as a `Fixed_Directory`.
- **A read-only tree has a contract and a shared implementation.** The zip view serves a complete read-only tree (ADR 0074, sections 3 and 9). Its root and each subdirectory are `Files.Kinded_Directory` with `Timestamped`, and its files serve `Text.Lines`, `Files.File`, `Open_Seekable_Reader` and `Timestamped`. The tree and its tests are a library.
- **Names are exact.** `Find_Entry` matches a name exactly, by contract (#2029). Petal completes without regard to case, and suggests a near name when one is not found (#2030).
- **Times are UTC.** `Core.Units.Time` counts from 1970-01-01 UTC (ADR 0053). Rose keeps no time zone.
- **A persistent process is part of the base system.** A package can't contain one yet (ADR 0077, section 2), and the base system never needs a package.
- **A stick can go at any moment, and a restore makes every stick go** (ADR 0070, sections 4 and 5). Caps to what was served from it fail from then on, and a stick found after a restore is served as new.

## Decision

### 1. One persistent process, `media`

- **`media` reads every stick.** It is a persistent process of the base system. The install saves it after `usb-storage`, with `requires_block_devices`, and init launches it after `zones`, which gives it the system's zone (ADR 0079, section 7; #2160). It registers with `Storage.Block_Devices`, and takes each stick's `Removable_Block_Array` as it comes.
- **It serves the trees of every stick that is in.** For each one it reads the partition table (section 5), and for each FAT file system on it, serves a tree (section 4).
- **It never calls a client.** Clients call it, as they call any directory, and it calls only `usb-storage`, for blocks, and through its block arrays, and `zones`, for the system's zone when a stick comes (ADR 0079, section 7). A stick that answers slowly holds up the calls to that stick's tree.
- **It is `Restorable`,** and keeps no stick across a restore (section 7).

A process for each stick was considered (see Alternatives), but Rose has no way to launch a process when a device comes.

### 2. `//media`, an entry of `system`

- **`media`'s root is a directory** that lists one entry for each file system on each stick that is in. It is read-only and `Observable` (ADR 0061), so a client that watches it, such as a file browser or a trellis status script, learns when a stick comes or goes.
- **The installer links it into `system` as `media`,** as it links `library` (ADR 0050, section 3). The root's cap is never rescinded: it is the same directory, empty or not, for as long as `media` runs, and across restores.
- **Petal names it `//media`,** as it names `//library` (ADR 0050, section 4): it adds `media` to its table when `system` has it. `//media/backup` and `//system/media/backup` are the same directory.
- **Every session reaches it,** since every session's petal holds `system`. Anyone who can plug in a stick already has the machine in front of them, and the tree is read-only.
- **ADR 0050, section 4, is amended:** `library` is no longer the only named directory that the system provides as an entry of `system`.

### 3. Names in `//media`

- **A file system is named by its volume label,** in lower case: a stick labelled `BACKUP` appears as `//media/backup`.
  - The label comes from the boot sector, or from the root directory's volume label entry, which wins if both are set, as it does in Windows.
  - Trailing spaces are dropped. A character that a Rose name can't hold, such as `/` or `;`, becomes `-`.
- **Without a label, or when the name is taken,** the file system is named `stick-N`, with the lowest N that is free: `stick-1`, `stick-2`. A label that `NO NAME` fills, as `mkfs` and many cameras leave it, counts as none.
- **A stick with several FAT partitions** gives an entry for each, named in the same way, in partition order.
- **A name lasts while the stick is in.** A stick that comes back, by being plugged in again or after a restore, is named afresh, and may get another name if another stick has taken its name meanwhile.
- **A stick with no FAT file system on it still appears,** as `stick-N`, so that the user sees that it was found. Every operation on its tree fails, with a message that says why, such as "no FAT file system: the partition table has no FAT partition" (section 5).

### 4. A stick's tree

- **It is the tree of ADR 0074, section 3,** with the same contract and the same tests: the root and each subdirectory are `Files.Kinded_Directory` with `Timestamped`, and each file is text, read-only, with `Files.File`, `Open_Seekable_Reader` and `Timestamped`. The tree library that the zip command and the zip view share is given FAT's directories and files to serve.
- **No operation fails because the tree is on a stick,** apart from the stick going (section 7). A client is never given a writable interface.
- **A seek costs what a client expects.** `media` keeps each open file's cluster chain as a list of runs, built the first time the file is read, so a seek walks the runs, not the FAT.
- **Names in the tree:**
  - Each entry's long (VFAT) name, from UTF-16 to UTF-8, when it has a valid one (its checksum matches its short name).
  - Otherwise its 8.3 name, from code page 437, with the case flags that Windows NT sets for an all-lower-case base or extension.
  - Hidden and system entries are listed. The volume label entry, `.` and `..` are not.
- **Lookups are exact,** as in every other Rose directory (#2029). `Find_Entry ("readme.txt")` does not find `README.TXT`. Petal's completion and its "did you mean" (#2030) help a user who types the wrong case. FAT doesn't allow two names in one directory that differ only in case, so a tree never has two entries that a case-blind match would confuse.
- **Times are read in the system's zone** (amended by ADR 0079, section 7). FAT stores local time, with no zone. `media` asks `zones` for the system's zone each time a stick comes, and reads the stick's times in it, so a change to the system's zone holds from the next stick. A time in a daylight-saving gap or overlap is read with the earlier offset. Without `zones`, the times are read as UTC. A stick written in another zone shows times off by the difference. Each directory entry gives modified and created times. Created has 10 ms resolution and modified 2 s. The accessed date is not served.

### 5. What it reads

- **FAT12, FAT16 and FAT32,** with the type decided from the cluster count, as Microsoft's specification says, never from the type string in the boot sector.
- **Layouts:**
  - A "superfloppy" with no partition table, whose first block is a FAT boot sector.
  - An MBR, with each primary partition of a FAT type (01, 04, 06, 0B, 0C, 0E) read as a FAT file system. Extended partitions and GPT are left out for now (see Open questions).
- **Anything else fails,** with a message that says why, as the zip view does (ADR 0074, section 6). Examples: a boot sector that contradicts itself, a cluster chain that loops or leaves the volume, or a directory entry past the volume. `media` checks what it reads before it serves it, and doesn't guess from a partial read. A fault found in one file fails the operations on that file only.

### 6. Blocks and buffers

- **`media` reads through the block array,** as many blocks as it needs in one call, with an invoke buffer of 64 KiB, as `block_probe` has (#1780). It keeps a small cache of FAT and directory blocks for each stick.
- **It never writes,** and never releases a stick's block array, which would eject the stick for every holder (#1780).

### 7. Unplugging and restore

These follow ADR 0070, sections 4 and 5.

- **When a stick goes,** `media` rescinds every cap that it gave out to the stick's trees: directories, files and readers. Every call through any copy of one fails, in whichever process holds it. The stick's entries leave `//media`, and its observers are told.
- **After a restore,** every stick has gone. `media` rescinds every tree's caps, and `//media` is empty until `usb-storage` offers the sticks again, each as a new block array, which gets a new tree. Caps to an old tree fail, since the stick may have been changed while the machine was off.
- **A current directory on a stick that has gone** fails like any directory that has gone: petal's next use of it fails, and says so.

## Consequences

- An installed system reads a USB stick's files, at `//media/<label>`, in every session, with every read-only operation that `//home` offers.
- `system` gains an entry, and petal's table a name. Petal learns `//media` the way it learned `//library`.
- The zip command, the zip view and `media` share one read-only tree library and one set of tree tests. A fix in one fixes all three.
- `media` is one process for every stick. A stick that hangs holds up only that stick's tree, but one that makes `media` fail takes every stick's tree with it until the next boot.
- The install list gains `media`, after `usb-storage`, on every install. An update doesn't launch new programs ([ADR 0031](0031-updating-an-installation.md)), so a system installed before this gets `media` only with a fresh install, as it gets `usb-storage`.
- Times from a stick written in a zone other than the system's are off by the difference (ADR 0079, section 7).
- A stick can't be ejected from Rose yet: it is pulled out.

## Alternatives considered

- **A process for each stick,** launched when it comes and ended when it goes. A broken stick could then only fail its own process. Rose has no way to launch a process on a device event, and a launched process would have to be found, named and wired into `//media` by something persistent anyway, which is `media`.
- **Naming by number only,** `//media/stick-1`. Names never depend on a label or clash, but the user has to work out which stick is which. Labels are what the user wrote on the stick, and what other systems show.
- **A right to reach `//media`,** in `Users.Rights`. It would protect a shared machine from a user who reads another's stick, but whoever plugs a stick in is at the machine, and an admin step before anyone could read a stick costs more than it protects.
- **Lookups that ignore case,** as FAT and Windows do. The stick would be the one Rose directory that ignores case, and a path that works on the stick would stop working after a copy to `//home`. Petal's completion covers the typing.
- **Times read in a fixed zone other than UTC.** Without a zone in Rose, any other choice is a guess.

## Open questions

- **GPT and extended partitions.** Few sticks have them. GPT could use the parser that init already has.
- **exFAT,** which large sticks and SD cards over 32 GB usually have. It needs its own issue. Its specification is published, and it would be served by `media` too.
- **Writing to a stick,** and ejecting one from Rose (`Release` on the block array, from a command that a user runs).
- **Other removable media,** such as a second IDE disk or a CD, which `media` could serve if a block device server gave them out through `Storage.Block_Devices`.
