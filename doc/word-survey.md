# Survey of Word and Word_32 (#1791)

This survey prepares for the x86_64 target (#1762). ADR 0069, as amended by #1791, makes `Rose.Words.Word` the machine's word: `Word_32` on i686 and `Word_64` on x86_64. An invocation's data words are `Word`s, so that one data word can carry an address or a size in memory. Anything with a width of its own spells it, as `Word_32` or `Word_64`: stored formats, hardware formats, and arithmetic that depends on 32 bits.

So the work for #188 and #1766 is to find the places that spell a width wrongly. A fixed-width value declared as `Word` would grow on x86_64. A machine-sized or IPC value declared as `Word_32` would not grow. This survey lists both.

It describes main at 7f1d9c2d (2026-12-19): the Ada sources outside the submodules and generated code. It changes no code.

## How it was done

- **Lines:** every line in those sources that names `Word` or `Word_32` as a whole word: 3,214 lines in 304 files.
- **Classification:** each line was read in its context and put in one group.
- **Cross-check:** the result was checked against the compiler's cross-reference information (the `.ali` files of a full build). A line the compiler doesn't record as a reference to `Rose.Words.Word` or `Word_32` is a *name only* line: a variable, parameter, function or comment called `Word`, or aragain's own 16-bit `Z_Machine.Word`.
- **Files the build doesn't compile:** for the host unit tests, the block device client and the x86_64 placeholders, the classification by reading stands.

The groups:

| Group | Meaning | Should be spelled |
|---|---|---|
| IPC | sent or received as invocation data words, or built from them | `Word` |
| stored | a field of something on disk, in the log, or in a replaced program's saved state | its fixed width |
| hardware | a width fixed by a device or the CPU | its fixed width |
| machine | an address, a size in memory, a register, a page number turned into an address | `Word` or an address type |
| 32-bit arithmetic | counters, flags, ids, colours, coordinates, bit sets | either, unless it depends on 32 bits |
| declaration | `with`, `use` and `use type` clauses, and `Rose.Words` itself | none |
| name only | not `Rose.Words` at all | none |

## Counts

By area:

| Area | IPC | stored | hardware | machine | arithmetic | declaration | name only |
|---|---|---|---|---|---|---|---|
| `src/servers` (mem, store, log, checkpoint) | 110 | 172 | 0 | 140 | 46 | 34 | 32 |
| `src/servers` (others) | 150 | 40 | 116 | 22 | 18 | 49 | 29 |
| `src/kernel` | 113 | 28 | 32 | 70 | 57 | 34 | 5 |
| `src/arch` | 0 | 0 | 35 | 55 | 2 | 0 | 0 |
| `src/boot` | 0 | 0 | 48 | 34 | 22 | 0 | 0 |
| `src/base` | 15 | 90 | 0 | 2 | 0 | 3 | 1 |
| `src/formats` | 0 | 0 | 28 | 2 | 0 | 0 | 0 |
| `src/library` | 98 | 42 | 28 | 26 | 93 | 18 | 208 |
| `src/drivers` | 243 | 58 | 30 | 2 | 115 | 18 | 2 |
| `src/utilities` | 219 | 12 | 3 | 8 | 79 | 21 | 255 |
| `rts` | 2 | 0 | 0 | 0 | 0 | 0 | 0 |
| **Total** | **950** | **442** | **320** | **361** | **432** | **177** | **532** |

By how each line spells the type (the few lines that use both are left out):

| Group | `Word` | `Word_32` | Lines to change |
|---|---|---|---|
| IPC | 837 | 111 | the 111 spelled `Word_32`, apart from cap slot numbers |
| stored | 45 | 397 | the 45 spelled `Word` |
| hardware | 54 | 266 | the 54 spelled `Word` |
| machine | 253 | 107 | the 107 spelled `Word_32`, apart from i686's own files |
| 32-bit arithmetic | 224 | 206 | those that depend on 32 bits |

What the counts say:

- **One line in six is not the type.** 532 of the 3,214 lines only use the name. The real uses are 2,505 lines, after taking out the 177 declarations as well.
- **The code mostly spells widths already.** Of the 762 lines in stored and hardware formats, 663 say `Word_32`. Of the 948 IPC lines, 837 say `Word`.
- **Most machine-sized values grow for free.** 253 of the 361 are spelled `Word`. Most of them are page numbers, which ADR 0069 decision 2 keeps below 2^20, so growing does no harm.
- **The system call library is ready.** `Rose.System_Calls` already sends a `Word_64` as one data word when `Word` is 64 bits (`Default_32_Bit`), and `Rose.Invocation` sends an object id as one word or two (`Object_Id_Words`).

## The work list

### Stored formats spelled `Word`: change to a fixed width

These 45 lines grow on x86_64, and change a format that should be the same on both architectures. Since #188 amended ADR 0069, the state a replaced program hands over is not such a format: it uses the machine's types, so the rows marked *handover* below stay as they are. Where the record has a representation clause, the compiler will catch the change. Where it doesn't, nothing will, so these come first.

| File | Lines | What |
|---|---|---|
| `src/drivers/screen/src/screen-framebuffer.adb` | 202-206, 321-325 | the state a replaced screen driver hands over (*handover*) |
| `src/servers/mem/src/mem-processes.adb` | 265, 411, 417, 2166-2169, 2352, 2429, 2431, 2509 | segment fields saved in the checkpoint |
| `src/servers/mem/src/mem-processes.ads` | 339, 347, 349, 357 | the same |
| `src/servers/isofs/src/isofs-directories.adb` | 165, 166, 185, 976, 977, 1015, 1252, 1255 | ISO 9660 fields |
| `src/drivers/trellis/src/trellis_server.adb` | 2639, 2640, 2650, 2651, 3404, 3405 | the state a replaced trellis hands over (*handover*) |
| `src/servers/mem/src/mem-page_log.adb` | 151, 170, 247 | log entry fields |
| `src/drivers/screen/src/screen_server.adb` | 717, 993 | saved state (*handover*) |
| `src/servers/store/src/store-devices.adb` | 2615, 2626 | store records |

### Hardware formats spelled `Word`: change to a fixed width

| File | Lines | What |
|---|---|---|
| `src/servers/init/src/init-grants.adb` | 27, 46, 62, 76, 120, 166, 184, 185, 226, 242, 246, 247, 251, 264, 267, 270, 290, 320, 368-370, 423, 434, 467, 468 | device pages, port ranges and interrupt lines granted from the boot information |
| `src/servers/init/src/init-grants.ads` | 29, 30, 38, 47-49, 62, 83, 94, 101, 102 | the same |
| `src/drivers/screen/src/screen-framebuffer.adb` | 17, 22, 51, 139, 140, 143 | the framebuffer tag and pixel format |
| `src/boot/rose-multiboot.adb` | 15, 17, 19 | multiboot tag fields |
| `src/kernel/processes/rose-kernel-processes.adb` | 255, 1618 | |
| `src/kernel/rose-kernel-interrupts.ads` and `.adb` | 13, 49; 74 | interrupt vectors |
| `src/servers/console/src/console-calls.adb` | 198, 200 | |
| `src/servers/init/src/init-installer.adb` | 198, 287 | |

Many of the `init-grants` values are page numbers and port numbers passed on over IPC. Those can stay `Word` if the record that holds them has no fixed layout. Each needs a look rather than a mechanical change.

### IPC spelled `Word_32`: change to `Word`

These 111 lines would keep a data word at 32 bits on x86_64. Most should become `Word`. Two kinds stay 32-bit:

- **Cap slot numbers** stay 32 bits by decision 4: `Rose.Capabilities.Capability is new Word_32` (`rose-capabilities.ads:7`) and its uses.
- **Words that are also written into a byte stream** keep their width there. For example, `Rose.Surface_Events` packs events into a buffer: the stream format stays `Word_32`, and only the data word grows.

By file:

| Lines | File |
|---|---|
| 14 | `src/utilities/run_self_tests/src/tests-interrupts.adb` |
| 9 | `src/drivers/process_probe/src/probe_server.adb` |
| 15 | `src/library/rose/rose-surface_events.adb` and `.ads` (stream format: see above) |
| 8 | `src/library/kernelapi/system-calls/rose-system_calls.adb` and `.ads` |
| 5 | `src/drivers/screen/src/screen_server.adb` |
| 5 | `src/kernel/capabilities/rose-kernel-capabilities-kernel_caps.adb` |
| 4 | `src/servers/mem/src/mem-page_log.adb` (271-274) |
| 4 | `src/servers/mem/src/mem-server.adb` |
| 4 | `src/base/rose-cap_readings.ads`, `src/base/rose-process_readings.ads` (buffer layouts: these are stored formats, and stay) |
| 3 each | `memory_surface_server.adb`, `rose-kernel-processes.adb`, `test_surface_events.adb`, `elf-server.adb`, `init-boot_steps.adb`, `tests-display.adb` |
| 2 each | `trellis_server.adb`, `rose-devices-port_io.adb`, `checkpoint-server.adb`, `init-self_tests.adb`, `tests-processes.adb`, `tests-screen.adb` |
| 1 each | `observe_server.adb`, `rose-kernel-capabilities-arch.adb`, `rose-capabilities-layout.ads`, `rose-capabilities.ads` (stays), `rose-ui-events.adb` and `.ads`, `ata-server.adb`, `mem-calls.adb`, `mem-processes.adb` and `.ads`, `scan-driver.adb`, `store-devices.adb` and `.ads` |

`Get_Word_32` calls are not counted here. Where the value is really 32 bits, such as a colour or a key, `Get_Word_32` is right.

### Machine-sized values spelled `Word_32`

Of the 107 lines, 57 are in i686's own files: the register frame in `Rose.Kernel.Arch`, the interrupt table, the GDT, string I/O in `Rose.Arch`, and the i686 page table. They stay as they are, and x86_64 gets its own.

The rest should become `Word` or an address type:

- **`Rose.Addresses`** (`src/base/rose-addresses.ads:30`): `Virtual_Address is new Word_32`, while `Physical_Address is new Word` (line 16). Both should derive from `Word`. `To_Virtual_Address`, an unchecked conversion from `System.Address`, is then the right size. It is used in `rose-invocation-trace.adb:85-86`, `rose-kernel-debug.adb:124-125`, `rose-kernel-invocation.adb:45` and `rose-kernel-processes.adb:510, 3701, 3824`.
- **`Rose.Kernel.Processes`** (`.ads:593, 600, 1028, 1076, 1212`, `.adb:251, 1828, 4515`): the fault address, the start address, and the user address of the invocation record.
  - `Saved_Stack_Value` (`.ads:1028`, no uses) and `Saved_Process_Address` (`.ads:1212`, never written) look dead, and can be removed instead of changed.
- **`Rose.Kernel.Invocation`** (`.ads:17, 28`, `.adb:86, 251`): `Is_Valid_Invocation_Record` and `Fault_Invocation_Record` take the record's address from `mp.s` as `Word_32`.
- **`Rose.Kernel.Processes.Init`** (307, 369, 370) and **`Rose.Kernel.Processes.Debug`** (131, 132, 150).
- **`Rose.Kernel.Heap`** (16) and **`Rose.Kernel.Modules.Init`** (11): `Boot_Mapped_Bound`, imported from `boot.s`.
- **`Rose.Multiboot`** (`.adb:267, 274, 586, 588`, `.ads:54`). Tag addresses are better held as `System.Address`.
- **Printing:**
  - `Rose.Boot.Console` (`.adb:426, 434, 437-439, 604`, `.ads:32`), `Rose.Kernel.Physical_Memory` (168-178) and `Rose.Kernel.Errors` (35, 37) all print addresses through `Put (Word_32)`. A `Put (Word)` covers them.
  - In userland, `page_probe_server.adb:243` and `mem-processes.adb:2293` need the same.
- **ELF:** `elf-loader.adb:94, 246` and `elf-segments.ads:34, 35` are ELF32 fields used as addresses. x86_64 needs ELF64 records in `Elf.Format` and `Rose.Formats.ELF`. The `Valid` and `Disjoint` proofs in `Elf.Segments` already work in `Word_64` against a limit, so they carry over.
- **The x86_64 placeholders:** the registers in `src/arch/x86_64/rose-kernel-arch.ads:7-10` must be `Word_64`. `src/kernel/arch/x86_64/rose-kernel-page_table.adb:213, 220` lays a 32-bit word over a 64-bit page table entry.

### Arithmetic that depends on 32 bits

Most of the 224 arithmetic lines spelled `Word` are counters, sizes in pixels, keys and modifier bits, which don't mind growing. These do mind, because they read a word as signed by comparing it with 2^31:

- `src/library/ui/rose-ui-events.adb:6-7`;
- `src/drivers/surface-console/src/surface_console-server.adb:789-790`;
- `src/library/rose/rose-lists-any.adb:386`, `rose-lists-schema.adb:101` and `rose-lists-text.adb:127`.

On x86_64, a negative value sent as a 64-bit word reads as a large positive one. These should encode signed values through a signed type, or test against `Word'Modulus / 2`.

The hashes in `page_holder.adb:59` and `page_probe_server.adb:99` already use `Word_32`. The trellis tests that use `Word'Last` (`test_trellis_layout.adb:31`, `test_trellis_sign_in.adb:51`, `test_trellis_toolbar.adb:161`) test clipping, and still work with a larger `Word'Last`.

## Crossings: a `Word` stored in a fixed width

On x86_64 a `Word` can hold more than a 32-bit stored field. Each place that stores a data word or a machine-sized value into such a field needs a check that it fits, or a decision that it always will.

**Page numbers.** These are safe while decision 2 keeps them below 2^20, and one static check covers them all:

- the checkpoint tables: `checkpoints.ads:158-159, 179, 605-607` and `processes-snapshot.adb:1125-1126, 1154`;
- the segments mem saves: `mem-processes.adb:2553-2555`;
- the log's `Page_Reference` (`mem-virtual_map.adb:170, 650`), which packs a page into 24 of 40 bits.

**Object ids.**

- `store-devices.adb:947` stores `Owner := Word_32 (Object_Id)` on disk. It relies on process object ids below 2^32, which is documented but not checked.
- `init-calls.adb:295` sends an object id as one launch word. It is fine on x86_64 and needs a check on i686.

**Saved state with `Storage_Count`.** `file_store` writes `Storage_Count` with `'Write` (633, 698, 959, 1066). That grows from 4 to 8 bytes on x86_64, so it needs a fixed-width type or a new format version.

**What a 64-bit `Word` removes.** With 32-bit data words, every address or size in memory sent as a data word would have needed a range check. With a machine-sized `Word`, these all fit:

- the entry point from the elf server;
- `Take_Physical_Memory`'s reply;
- the device window address in `screen-framebuffer.adb:182`;
- `mem-calls.adb:463`;
- `Send_Storage_Offset`;
- the buffer length in `petal-command_launch.adb:1171-1172`.

## Fix whatever the architecture

**All servers build with checks off (`-gnatp`).** So a narrowing conversion that raises in a driver or the library truncates silently in a server. These are wrong on i686 today, or will be:

1. **The boot memory map** (`src/boot/rose-multiboot.adb:487-503`): a bug on i686 with more than about 3.5 GB of RAM.
   - `Process_Memory_Region` reads only the low 32 bits of each entry's 64-bit base and length, then adds them in `Word_32`.
   - So a region at 4 GB with a length of 1 GB is reported as usable from 0 to 1 GB, which overlaps real low memory.
   - A region that ends exactly at 4 GB gets a bound of 0.
   - Both halves should be read into `Word_64`, and the sum taken in `Word_64`.
2. **Disks over 2 TB.**
   - **The swap size in the disk layout:** `scan-driver.adb:134` takes `Word_32 (Last_Usable + 1 - Swap_Start)`, which wraps silently.
   - **The partition's block count:** `partition-server.adb:227` takes `Word (Device_Block_Count) / Word (Block_Size_Ratio)`, which wraps silently past 2^32 device blocks.
   - **The block device client** (`rose-devices-block-client.adb:71, 115, 182`) sends and receives block numbers as one word. It raises rather than wraps.

   The first two were written in 32 bits because the run-time system had no 64-bit division. On x86_64 the client's word grows and the limit goes away, but it stays on i686.
3. **The framebuffer page count** (`screen-framebuffer.adb:64`, `Pages_Needed`): pitch × height is multiplied in `Word` with no check. The copy routine (110-122) computes byte offsets in `Word`, and is safe only because `screen_server.adb:342-348` clips the rectangle first.
4. **The log's sequence number** (`log-server.adb:1576`, `mem-page_log.adb:276`, `mem-cleaning.adb:183, 202, 353, 438, 466`): `Last_Sequence` is cut to 32 bits, then compared with 64-bit sequences. It goes wrong after 2^32 log entries.
5. **Total memory in megabytes** (`mem-calls.adb:258`): `Total_Available * 4096 / 1024 / 1024` wraps to 0 with 4 GB of RAM. It is only printed.
6. **`Report_Segment`** (`mem-processes.adb:2166-2169`) truncates a 64-bit object id before multiplying it. It is only printed.
7. **A data word's virtual page** (`mem-calls.adb:122`): `mod 2 ** 20` silently drops the high bits of a page the kernel sends.
8. **PCI memory BARs** (`pci-server.adb`, `Get_BAR`; `rose-devices-pci.ads:85`): a 64-bit BAR above 4 GB is reported as size 0.
9. **A 64-bit millisecond delay** (`dns-server.adb:427`, `net-server.adb:1883`): it is converted to a timer word, which raises after about 49.7 days on i686. `Word'Min` would be safer.
10. **The message length in petal** (`petal-command_launch.adb:1171-1172`): it converts to `Natural` before taking the smaller of two lengths, so a length of 2^31 or more raises instead of being capped.
11. **Wrapping additions:** `rose-crtl.adb:185`, `To_Integer (Wanted) + Page_Size - 1`, wraps for an address in the last page.
12. **LBA28 commands** (`ata-commands.adb:876`): `Word_32 (Address)` is safe only because LBA28 is used below 2^28. An assertion would make that explicit.
13. **An executable's size** (`restore-installer.adb:1139`) is sent as a `Natural`, which caps executables at 2 GB with no check.

## Also relies on identity mapping

Two drivers give the device a process address as if it were physical. Both rely on device pages being mapped one-to-one below 4 GB, which x86_64 must keep:

- `ata-dma.adb:162`, the PRD;
- `virtio_net-device.adb:436-440, 470`, the descriptors and the queue's page frame number.

## Generated code and submodules

The code idle generates is not counted here; #1770 covers it. The submodules (leander, raven and hac) are left out.
