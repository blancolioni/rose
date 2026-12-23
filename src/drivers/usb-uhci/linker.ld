ENTRY (_start)

SECTIONS
{
    /* The DMA pages are identity-mapped, at 0x40000 to 0x5FFFF (the
       device-pages cap in usb-uhci.driver), so the image starts above
       the first megabyte (#291, #1778). */

    . = 0x00100000;

    .text : {
        *(.text)
    }

    .rodata : ALIGN (0x1000) {
        *(.rodata)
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

ASSERT (ADDR (.text) >= 0x00060000,
        "usb-uhci: the image overlaps its DMA pages at 0x40000")
