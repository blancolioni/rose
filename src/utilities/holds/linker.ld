OUTPUT_FORMAT(elf32-i386)
ENTRY (_start)

SECTIONS
{
    .text : {
        *(.text)
    }

    .rodata : ALIGN (0x1000) {
        *(.rodata)
    }

    /* The command's metadata (ADR 0002), which the shell's registry
       reads from the executable, and is kept even if unreferenced
       sections are discarded. Unlike other commands, holds loads it:
       holds reads its own declaration from it, to say what each cap it
       was sent is (#1038). Exec finds it by its name in the section
       headers, wherever it is. */

    .rose_command : {
          KEEP (*(.rose_command))
    }

    /* The unwind tables, for exception propagation (#170). */

    .eh_frame_hdr : {
        __eh_frame_hdr_start = .;
        *(.eh_frame_hdr)
    }

    .eh_frame : {
        KEEP (*(.eh_frame))
    }

    .gcc_except_table : {
        *(.gcc_except_table .gcc_except_table.*)
    }

    .data : ALIGN (0x1000) {
        *(.data)
    }

    .bss : {
        *(COMMON)
        *(.bss)
    }

    .note : {
          *(.note)
    }

    .debug : {
          *(.debug)
    }
}
