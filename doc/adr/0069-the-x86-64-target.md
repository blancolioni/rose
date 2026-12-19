# 69. The x86_64 target

- **Status:** Accepted
- **Date:** 2026-12-19
- **Related:** #1762 (the tracking issue), #185 (boot into long mode), #186 (exception, interrupt and system call entry), #187 (`src/arch/x86_64`), #188 (`Rose.Words`), #189 (the invocation record), #190 (one `ARCH` setting), #461 (`invlpg` on x86_64), #191 (multiprocessor support, 0.7.0)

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

### 1. A `Word` stays 32 bits

`Rose.Words.Word` stays `Word_32` on every architecture. It is the unit of IPC and of anything stored: invocation data words, idle's encodings, checkpoint tables, structured files and the log. They are the same on both architectures.

Machine-sized values get their own types, which follow the architecture:

- `Rose.Words.Machine_Word`, `Word_32` on i686 and `Word_64` on x86_64, for register contents and the kernel's own arithmetic on addresses;
- `Rose.Addresses.Physical_Address` and `Virtual_Address`, declared from `Machine_Word`.

Code that converts between `System.Address` and `Word` moves to the address types. A value that is sent or stored as a `Word` stays a `Word`.

This is #188's option 2. Option 1, a 64-bit `Word`, would change every encoding idle generates and every stored format, and touch most of those 1,437 lines, for no gain while processes fit in 4 GB (decision 2).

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

The record keeps its 32-bit header, control word, caps and data words. Only the buffer fields follow the machine:

| | i686 | x86_64 |
|---|---|---|
| `Buffer_Address` | byte 72, 32 bits | byte 72, 64 bits |
| `Buffer_Length` | byte 76, 32 bits | byte 80, 64 bits |
| Record size | 20 words (80 bytes) | 22 words (88 bytes) |

The representation clause is declared per architecture, and the offsets that `mp.s` uses are generated from it, or checked against it by a build step, so the two can't drift.

### 5. FPU and SSE state are switched as on i686

i686 already saves the 512-byte `fxsave` area lazily: `CR0.TS` is set when the process that owns the FPU isn't the one about to run, and the first FPU or SSE instruction saves and restores the state. x86_64 does the same. Every x86_64 processor has SSE2, and the compiler uses it for floating point, so the lazy switch matters more there but works unchanged.

### 6. Checkpoints belong to one architecture

A checkpoint holds the kernel's process tables, which hold saved registers and FPU state in the architecture's layout. A system checkpointed on one architecture is never restored on the other:

- the checkpoint header records the architecture, and restore refuses a checkpoint for the other one;
- `Kernel_Table_Version` keeps one number for both, and changes when either layout does.

Files and the store are the same on both, by decision 1, so a later "move to x86_64" could copy files across. It isn't planned.

### 7. i686 stays the primary architecture for now

Every change keeps i686 building and passing its tests. `ARCH` defaults to i686. CI builds both architectures as soon as the x86_64 kernel links, and boot-tests x86_64 when it passes test-boot. Which architecture the release images are built for is decided when x86_64 passes the same tests as i686.

## Consequences

- The port is mostly in `src/arch`, `src/asm`, `src/kernel/arch`, the two run-time systems, the ELF loaders, and the build. Programs that send words, and the formats they store, don't change.
- **New per-architecture code:** `Rose.Words.Machine_Word`, `Rose.Addresses`, the invocation record's representation clause, `Kernel_Address`, both run-time systems (`system.ads`, `start.c`, the unwinder's `dl_find_object` layout), and the inline assembly listed above.
- **ELF64:** the kernel's init loader, `Rose.Formats.ELF` and the elf server read 64-bit images.
- **idle** keeps its encodings. Where generated code encodes a `Storage_Count` or an address, it must encode a fixed width, not the machine's: on x86_64 `Storage_Count` is 64 bits.
- **The submodules** (HAC, Leander and Skit, Raven) are portable Ada, but each needs a 64-bit check.
- **The 4 GB limits stay** until a later ADR. A machine with more memory uses only its first 4 GB.
- **Test scripts and the nightly** take `ARCH`, and run `qemu-system-x86_64` for x86_64. Bochs needs an x86_64 build of its own.

## Alternatives considered

- **A 64-bit `Word` (#188 option 1).** It would make a 64-bit value one word, but changes every encoding and stored format, and the two architectures could no longer share files. Not worth it while processes fit in 4 GB.
- **64-bit address spaces from the start.** Page numbers in IPC, mem's tables and the checkpoint tables would all widen at once, as well as the port itself. Doing it later, on a working x86_64 system, keeps each step testable.
- **`int` for system calls.** It works on every processor, but i686 already left it for `sysenter`, and `syscall` costs less.
- **x86_64 only, dropping i686.** Rose would have no working system while the port was under way, and the i686 tests are what tell us the x86_64 one is right.
