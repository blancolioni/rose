# 69. The x86_64 target

- **Status:** Accepted
- **Date:** 2026-12-19
- **Related:** #1762 (the tracking issue), #185 (boot into long mode), #186 (exception, interrupt and system call entry), #187 (`src/arch/x86_64`), #188 (`Rose.Words`), #189 (the invocation record), #190 (one `ARCH` setting), #461 (`invlpg` on x86_64), #191 (multiprocessor support, 0.7.0)
- **Amended by:** #1791, where a `Word` is the machine's word, because invocation data words carry addresses (decisions 1, 4 and 6); #188, where the state a replaced program hands over uses the machine's types (decisions 1 and 6); #2234, where x86_64 becomes the default architecture (decision 7); #2264, where releases ship both images (decision 7)

## Context

Rose runs on i686 only. The x86_64 sources are mostly the 2018 import:

| | i686 | x86_64 |
|---|---|---|
| `src/arch/<arch>` | 1,301 lines: GDT, IDT, PIC, port I/O, FPU state | 105 lines: `Outb`, `Inb`, `Halt` |
| `src/asm/<arch>` | `boot.s` and `mp.s`, 710 lines | `startup.s`, which never enters long mode |
| `src/kernel/arch/<arch>` page table | 988 lines | 248 lines, four levels, never built |
| Kernel and user run-time systems | `arch/i686` | none |

Everything else assumes i686 too:

- **The build.** 121 files pass `-m32`, 98 linker scripts say `OUTPUT_FORMAT(elf32-i386)`, 114 files name `build/i686`, and 23 run `qemu-system-i386`.
- **Words.** `Rose.Words.Word` is `Word_32`, and `Word_32` appears on 1,437 lines in 223 files. A `Word` is used both for machine-sized values (addresses, sizes) and as the unit of IPC and of stored formats (the invocation record, idle's encodings, the checkpoint tables, structured files).
- **Addresses.** `Rose.Addresses` has `Physical_Page_Address is mod 2 ** 20` (4 GB of physical memory), `Virtual_Address is new Word_32`, and `Kernel_Address` from `16#F000_0000#`.
- **The invocation record** is 20 words with a representation clause: `Buffer_Address` at byte 72 and `Buffer_Length` at byte 76, both 32 bits.
- **Machine code.** The system call page (`system_call_entry`, at `16#FFFF_0000#` in every process) uses `sysenter`; the kernel returns with `sysexit`. Inline assembly is in the virtio_net program, `Rose.Devices.GPT`, `Rose.Random`, `Rose.Kernel.Panic` and `Rose.Unsaved_Memory.Stacks`.

The toolchain is not a problem: the build server's GCC 16 is an x86_64 compiler, and builds i686 with `-m32` today.

The choices below decide how much of that has to change. Most of the cost is in the words and the address space, so those are the ones this ADR is for.

## Decision

### 1. A `Word` is the machine's word

`Rose.Words.Word` follows the architecture: `Word_32` on i686 and `Word_64` on x86_64. It is the unit of IPC: an invocation's data words are `Word`s, so that one data word can carry an address or a size in memory.

Anything with a width of its own spells it, as `Word_8`, `Word_16`, `Word_32` or `Word_64`, and is the same on both architectures:

- **stored formats:** checkpoint tables, the log, the store, structured files and file systems;
- **hardware formats:** device registers, PCI configuration, DMA descriptors, multiboot tags, ELF fields and page table entries;
- **arithmetic that depends on 32 bits:** hashes, sequence numbers that wrap, and values compared with `2 ** 31` to read them as signed.

The state a replaced program hands over is not a stored format in this sense. The old program and its replacement run on the same machine, and a checkpoint that holds the state belongs to one architecture (decision 6). Its fields use the types of the values they hold: a size, a position or a count in memory is a `Word` or a `Storage_Count`, and grows with the machine. A fixed 32-bit width there would build the 4 GB process limit of decision 2 into the format, and that limit is not permanent. Amended by #188: this list first included handover state.

`Rose.Addresses.Physical_Address` and `Virtual_Address` are declared from `Word`. Code that converts between `System.Address` and `Word` moves to the address types.

This is #188's option 1. Amended by #1791. This said that a `Word` stays 32 bits on every architecture, with a separate `Machine_Word` (#188's option 2). But data words carry addresses and sizes in memory: the entry point the elf server sends, mem's reply to `Take_Physical_Memory`, a device window's address, a page mem unloads, and `Send_Storage_Offset`. With 32-bit data words, each of those would need two words, or a check that it fits. #1791's survey of `Word` and `Word_32` found that the code mostly spells widths this way already: of the lines in stored and hardware formats, 663 say `Word_32` and 99 say `Word`. The system call library already sends a 64-bit value as one word when `Word` is 64 bits (`Default_32_Bit`, `Object_Id_Words`).

### 2. Processes fit in 4 GB, and so does physical memory

The first x86_64 Rose keeps the i686 limits:

- **A process's address space** is the low 4 GB, laid out as on i686: user pages below `16#F000_0000#`, and the system call page at `16#FFFF_0000#`. So `Virtual_Page_Address` stays 20 bits for user pages, and mem, exec, the elf server and the store don't change how they count pages.
- **Physical memory** is the first 4 GB. `Physical_Page_Address` stays 20 bits, and the checkpoint tables keep their page numbers.
- **The kernel** is linked in the top 2 GB, at `16#FFFF_FFFF_8000_0000#`, and built with `-mcmodel=kernel` instead of `-mcmodel=large`. It maps all of physical memory (at most 4 GB) at one base in the higher half, instead of i686's window (`Set_Window`). `Kernel_Address` becomes per-architecture.

Larger address spaces and more than 4 GB of memory are later work, with their own ADR: they change page numbers in IPC and in the checkpoint tables.

### 3. System calls use `syscall` and `sysret`

In 64-bit mode AMD processors don't have `sysenter`, so x86_64 uses `syscall`/`sysret`:

- The system call page keeps its address and its job: it saves what the call needs and executes `syscall` instead of `sysenter`. `Rose.System_Calls.Enter_Kernel` doesn't change.
- `syscall` doesn't switch stacks. The entry code loads the kernel stack itself, from a fixed slot while Rose has one processor (`swapgs` and per-processor data come with #191).
- `rcx` and `r11` hold the return address and the flags, so they carry no arguments.
- `STAR`, `LSTAR` and `FMASK` replace the `SYSENTER_*` model-specific registers. `FMASK` clears `IF` and `DF` on entry.
- A process that was interrupted returns with `iretq`, as i686 uses `iret`.

### 4. The invocation record has a layout per architecture

The record keeps its header and control word, and its caps stay 32-bit slot numbers. The data words and the buffer fields follow the machine:

| | i686 | x86_64 |
|---|---|---|
| `Data` | byte 24, 8 × 32 bits | byte 24, 8 × 64 bits |
| `Caps` | byte 56, 4 × 32 bits | byte 88, 4 × 32 bits |
| `Buffer_Address` | byte 72, 32 bits | byte 104, 64 bits |
| `Buffer_Length` | byte 76, 32 bits | byte 112, 64 bits |
| Record size | 80 bytes | 120 bytes |

Amended by #1791. This kept the data words at 32 bits and moved only the buffer fields, for an 88-byte record on x86_64.

A 64-bit value (`Word_64`, `Integer_64`, `Object_Id`, `Endpoint_Id`) takes one data word on x86_64, and two on i686, low half first. `Rose.Invocation.Word_64_Words` says how many, and the words after such a value are placed with it, in the kernel and in the code that idle generates, which is the same for both architectures (#1770).

The representation clause is declared per architecture, and the offsets that `mp.s` uses are generated from it, or checked against it by a build step, so the two can't drift.

### 5. FPU and SSE state are switched as on i686

i686 already saves the 512-byte `fxsave` area lazily: `CR0.TS` is set when the process that owns the FPU isn't the one about to run, and the first FPU or SSE instruction saves and restores the state. x86_64 does the same. Every x86_64 processor has SSE2, and the compiler uses it for floating point, so the lazy switch matters more there but works unchanged.

### 6. Checkpoints belong to one architecture

A checkpoint holds the kernel's process tables, which hold saved registers, FPU state and invocation records in the architecture's layout. A system checkpointed on one architecture is never restored on the other:

- the checkpoint header records the architecture, and restore refuses a checkpoint for the other one;
- `Kernel_Table_Version` keeps one number for both, and changes when either layout does;
- the state a replaced program hands over belongs to the running system in the same way, and uses the machine's types (decision 1).

Files and the store are the same on both, because their formats spell their widths (decision 1), so a later "move to x86_64" could copy files across. It isn't planned.

### 7. x86_64 is the default architecture, and i686 stays supported

`ARCH` defaults to x86_64, so a fresh clone builds and tests x86_64. Every change still keeps i686 building and passing its tests: CI builds, boot-tests and proves i686 with `ARCH=i686`, and boot-tests x86_64. One tree holds both architectures' builds at once (#2205), and the nightly builds and tests both.

Some things stay on i686 for reasons of their own. Bochs runs i686 only, because Bochs 3.1 raises a divide error on every 64-bit signed `idiv` (#2110). The book's capability layout tables describe the i686 records, and `make check-layouts` checks them on i686 only; they should gain x86_64 tables beside them, checked against the x86_64 build, as the invocation record's already has (#2262).

From 0.6.0, each release ships an image for each architecture, as the nightly does (#2264). A checkpoint belongs to one architecture (decision 6), so each architecture's image is tested at the release's tag on its own.

Amended by #2234. This said that i686 stays the primary architecture and that `ARCH` defaults to i686, until x86_64 passed the same tests as i686. It has since passed them, in CI and in the nightly (#1762, closed 2026-12-25). Amended by #2264: #2234's amendment kept the release images on i686 until a release decided otherwise.

## Consequences

- The port is mostly in `src/arch`, `src/asm`, `src/kernel/arch`, the two run-time systems, the ELF loaders, and the build. Programs that send words don't change: their words grow with the machine. The formats they store don't change either, once each spells its width.
- **Fixed widths spelled out (#1791):** a stored or hardware format declared with `Word` changes to `Word_32`, and arithmetic that depends on 32 bits says so. #1791 lists the places.
- **`Rose.Words.Word` takes its width from the compiler** (`Standard'Word_Size`), so it needs no per-architecture unit (#188). Host unit tests are built by the host's compiler, so on a 64-bit build host they already run with a 64-bit `Word`.
- **New per-architecture code:** `Rose.Addresses`, the invocation record's representation clause, `Kernel_Address`, both run-time systems (`system.ads`, `start.c`, the unwinder's `dl_find_object` layout), and the inline assembly listed above.
- **ELF64:** the kernel's init loader, `Rose.Formats.ELF` and the elf server read 64-bit images.
- **idle's encodings follow `Word`.** A `Word_64` parameter is one data word on x86_64 and two on i686, as `Send_Object_Id` already does. A client and its server are always built for the same architecture, so they agree. What generated code writes into a buffer or a file spells its widths (#1770).
- **The submodules** (HAC, Leander and Skit, Raven) are portable Ada, but each needs a 64-bit check.
- **The 4 GB limits stay** until a later ADR. A machine with more memory uses only its first 4 GB.
- **Test scripts and the nightly** take `ARCH`, and run `qemu-system-x86_64` for x86_64. Bochs needs an x86_64 build of its own.
- **i686 checks name their architecture** once x86_64 is the default (#2234): `ARCH=i686 make test`, and CI's i686 jobs set `ARCH: i686`.

## Alternatives considered

- **A 32-bit `Word` with a separate `Machine_Word` (#188 option 2).** This ADR first chose it, so that IPC and stored formats would be the same on both architectures. But an address or a size in memory sent as a data word would then need two words or a range check, everywhere one is sent. Stored formats don't need `Word` to stay 32 bits, only to spell their widths, which most already do (#1791).
- **64-bit address spaces from the start.** Page numbers in IPC, mem's tables and the checkpoint tables would all widen at once, as well as the port itself. Doing it later, on a working x86_64 system, keeps each step testable.
- **`int` for system calls.** It works on every processor, but i686 already left it for `sysenter`, and `syscall` costs less.
- **x86_64 only, dropping i686.** Rose would have no working system while the port was under way, and the i686 tests are what tell us the x86_64 one is right.
