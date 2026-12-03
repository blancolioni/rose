OUTPUT_FORMAT(elf32-i386)
ENTRY (_start)

SECTIONS
{
    /* The DMA pages are identity-mapped, at 0x20000 to 0x30FFF
       (boot.yaml), so the image starts above the first megabyte
       (#1233). */

    . = 0x00100000;

    .text : {
        *(.text)
    }

    .rodata : ALIGN (0x1000) {
        *(.rodata)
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

ASSERT (ADDR (.text) >= 0x00031000,
        "ata: the image overlaps its DMA pages at 0x20000")
