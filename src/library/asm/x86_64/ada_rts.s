# The entry of a boot module that ends when its main returns, for x86_64:
# the linker script projects/linker/boot-module.ld names _start.
#
# The kernel starts the module with RSP 16-byte aligned, so the call
# leaves main's frame aligned as the System V ABI expects.
#
# There is no exit: a module whose main returns faults on the ud2, which
# the kernel reports and handles like any other fault.  The i686 version
# raises int $0x30, which has no gate, and so faults too.

        .global _start
        .text
_start:
        call    main
        ud2
