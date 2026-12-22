OUTPUT_FORMAT(elf64-x86-64)
STARTUP(../../../build/x86_64/kernel/obj/boot.o)
ENTRY (boot)

/* Rose.Arch.Layout.Kernel_Image_Base: the kernel is linked 1 MB above
   it, in the top 2 GB (-mcmodel=kernel), and loaded at 1 MB. */

KERNEL_IMAGE_BASE = 0xFFFFFFFF80000000;

SECTIONS
{
    . = KERNEL_IMAGE_BASE + 0x100000;
    _ld_start = .;

    _ld_text = .;
    .text : AT(ADDR(.text) - KERNEL_IMAGE_BASE) {
        *(.text .text.*)
    }

    _ld_rodata = .;
    .rodata ALIGN (0x1000) : AT(ADDR(.rodata) - KERNEL_IMAGE_BASE) {
        *(.rodata .rodata.*)
        *(.eh_frame .eh_frame_hdr)
    }

    _ld_data = .;
    .data ALIGN (0x1000) : AT(ADDR(.data) - KERNEL_IMAGE_BASE) {
        *(.data .data.*)
    }

    . = ALIGN(0x1000);

    _ld_bss = .;
    .bss : AT(ADDR(.bss) - KERNEL_IMAGE_BASE) {
        *(COMMON)
        *(.bss .bss.*)
    }

    _ld_end = .;

    /DISCARD/ : {
        *(.note .note.*)
        *(.comment)
    }
}
