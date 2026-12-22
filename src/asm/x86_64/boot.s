#  x86_64 boot (#185, ADR 0069).
#
#  GRUB loads the kernel with Multiboot 2, as on i686, and enters boot in
#  32-bit protected mode with paging off, at the physical address that the
#  entry address tag gives. boot builds the boot page tables, enters long
#  mode, moves to the kernel's addresses in the higher half, and then does
#  what the i686 boot does: the GDT, the TSS, the IDT, the PIC, the system
#  call registers and the clock, and on to kernel_main.
#
#  The kernel is linked at KERNEL_IMAGE_BASE + 1 MB and loaded at 1 MB, so
#  until paging is on, a symbol's address less KERNEL_IMAGE_BASE is where
#  it is.

        .global boot
        .global boot_page_directory
        .global boot_mapped_bound
        .global kernel_page_directory

        .set MULTIBOOT2_HEADER_MAGIC, 0xe85250d6
        .set GRUB_MULTIBOOT_ARCHITECTURE_I386, 0
        .set MULTIBOOT_HEADER_LENGTH, multiboot_header_end - multiboot_header
        .set CHECKSUM, 0x100000000 - (MULTIBOOT2_HEADER_MAGIC + GRUB_MULTIBOOT_ARCHITECTURE_I386 + MULTIBOOT_HEADER_LENGTH)

#  The kernel's layout: these are Rose.Arch.Layout's, for x86_64.

        .set KERNEL_IMAGE_BASE,   0xFFFFFFFF80000000    # Kernel_Image_Base
        .set KERNEL_VIRTUAL_BASE, 0xFFFFC00000000000    # Kernel_Virtual_Base
        .set PHYSICAL_MAP_BASE,   0xFFFF800000000000    # Physical_Map_Base

        .set PHYSICAL_MAP_ENTRY,  (PHYSICAL_MAP_BASE >> 39) & 511     # 256
        .set HEAP_ENTRY,          (KERNEL_VIRTUAL_BASE >> 39) & 511   # 384
        .set IMAGE_ENTRY,         (KERNEL_IMAGE_BASE >> 39) & 511     # 511
        .set IMAGE_POINTER_ENTRY, (KERNEL_IMAGE_BASE >> 30) & 511     # 510

        .set TABLE_FLAGS,         0x03          # present, writable
        .set PAGE_FLAGS,          0x03          # present, writable
        .set LARGE_PAGE_FLAGS,    0x83          # present, writable, 2 MB

        .set PHYSICAL_MAP_GB,     4             # all of physical memory
        .set BOOT_PAGE_TABLES,    32            # the first 64 MB at KERNEL_VIRTUAL_BASE

        .set CR0_MP,              0x00000002
        .set CR0_EM,              0x00000004
        .set CR0_PG,              0x80000000
        .set CR4_PAE,             0x00000020
        .set CR4_OSFXSR,          0x00000200
        .set CR4_OSXMMEXCPT,      0x00000400
        .set MSR_EFER,            0xC0000080
        .set EFER_SCE,            0x00000001
        .set EFER_LME,            0x00000100
        .set MSR_STAR,            0xC0000081
        .set MSR_LSTAR,           0xC0000082
        .set MSR_FMASK,           0xC0000084

        .set KERNEL_CS,           0x08          # Rose.Arch.Kernel_CS
        .set KERNEL_DS,           0x10          # Rose.Arch.Kernel_DS
        .set SYSRET_BASE,         0x10          # sysret: SS = User_DS (24), CS = User_CS (32)
        .set TSS_SELECTOR,        0x28          # Rose.Arch.GDT.TSS_Selector
        .set SYSCALL_FLAGS_MASK,  0x600         # syscall clears IF and DF

        .set kernel_page_directory, boot_page_directory - KERNEL_IMAGE_BASE

        .text
        .align 8

multiboot_header:
        .long MULTIBOOT2_HEADER_MAGIC           # multiboot 2 magic
        .long GRUB_MULTIBOOT_ARCHITECTURE_I386  # architecture i386 protected mode
        .long MULTIBOOT_HEADER_LENGTH
        .long CHECKSUM

        # entry address tag: where boot is, while paging is off
        .short 3                                # type
        .short 0                                # flags
        .long 12                                # size
        .long boot - KERNEL_IMAGE_BASE
        .long 0                                 # pad to 8 bytes

        # framebuffer tag (#582), as on i686: ask for 1024x768x32,
        # optionally. A grub.cfg entry that wants text mode sets
        # gfxpayload=text after the multiboot2 command.
        .short 5                                # type
        .short 1                                # flags: optional
        .long 20                                # size
        .long 1024                              # width
        .long 768                               # height
        .long 32                                # depth
        .long 0                                 # pad to 8 bytes

        # end tag
        .short 0
        .short 0
        .long 8

multiboot_header_end:

#  A GDT for the jump into long mode only: create_gdt makes the kernel's.

        .align 8
boot_gdt:
        .quad 0
        .quad 0x00AF9A000000FFFF                # 0x08: 64-bit kernel code
        .quad 0x00CF92000000FFFF                # 0x10: kernel data
boot_gdt_end:

boot_gdt_pointer:
        .short boot_gdt_end - boot_gdt - 1
        .long boot_gdt - KERNEL_IMAGE_BASE

no_long_mode_text:
        .asciz "Rose: this processor has no 64-bit mode"

        .data
        .align 0x1000

#  The boot page tables. Four page directories of 2 MB pages map the
#  first 4 GB, and serve three times: as the identity map that boot runs
#  in until it moves to the higher half (top entry 0, which
#  Init_Page_Table clears), as the map of all physical memory (top entry
#  256), and, the first 1 GB of them, as the map of the kernel image (top
#  entry 511). The boot mapping, where the heap grows (top entry 384), has
#  4 KB pages, because the heap maps pages of its own over it.

boot_page_directory:                    # the top table (PML4)
        .skip 0x1000
boot_physical_pointers:                 # PDPT for the physical map
        .skip 0x1000
boot_physical_directories:              # 4 GB of 2 MB pages
        .skip 0x1000 * PHYSICAL_MAP_GB
boot_heap_pointers:                     # PDPT for the boot mapping
        .skip 0x1000
boot_heap_directory:
        .skip 0x1000
boot_page_table:
        .skip 0x1000 * BOOT_PAGE_TABLES
boot_image_pointers:                    # PDPT for the image
        .skip 0x1000

boot_mapped_bound:                      # Physical memory below this is mapped
        .quad BOOT_PAGE_TABLES << 21

# Reserve initial kernel stack space
        .set STACKSIZE, 0x4000
        .local stack
        .comm  stack, STACKSIZE, 16
        .comm  mbd, 4, 4                # the Multiboot information's physical address
        .comm  magic, 4, 4              # the Multiboot magic number

        .text
        .code32

boot:
        movl    %eax, magic - KERNEL_IMAGE_BASE
        movl    %ebx, mbd - KERNEL_IMAGE_BASE

        # a processor without long mode stops here, and says so
        movl    $0x80000000, %eax
        cpuid
        cmpl    $0x80000001, %eax
        jb      no_long_mode
        movl    $0x80000001, %eax
        cpuid
        btl     $29, %edx
        jnc     no_long_mode

        # the physical map: 2 MB pages from 0
        movl    $(boot_physical_directories - KERNEL_IMAGE_BASE), %edi
        movl    $LARGE_PAGE_FLAGS, %eax
        movl    $(512 * PHYSICAL_MAP_GB), %ecx
1:      movl    %eax, (%edi)
        addl    $0x200000, %eax
        addl    $8, %edi
        loop    1b

        movl    $(boot_physical_pointers - KERNEL_IMAGE_BASE), %edi
        movl    $(boot_physical_directories - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    $PHYSICAL_MAP_GB, %ecx
1:      movl    %eax, (%edi)
        addl    $0x1000, %eax
        addl    $8, %edi
        loop    1b

        # the boot mapping: 4 KB pages from 0
        movl    $(boot_page_table - KERNEL_IMAGE_BASE), %edi
        movl    $PAGE_FLAGS, %eax
        movl    $(512 * BOOT_PAGE_TABLES), %ecx
1:      movl    %eax, (%edi)
        addl    $0x1000, %eax
        addl    $8, %edi
        loop    1b

        movl    $(boot_heap_directory - KERNEL_IMAGE_BASE), %edi
        movl    $(boot_page_table - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    $BOOT_PAGE_TABLES, %ecx
1:      movl    %eax, (%edi)
        addl    $0x1000, %eax
        addl    $8, %edi
        loop    1b

        movl    $(boot_heap_directory - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    %eax, boot_heap_pointers - KERNEL_IMAGE_BASE

        # the image: the first 1 GB of the physical map's directories
        movl    $(boot_physical_directories - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    %eax, boot_image_pointers - KERNEL_IMAGE_BASE + 8 * IMAGE_POINTER_ENTRY

        # the top table
        movl    $(boot_page_directory - KERNEL_IMAGE_BASE), %edi
        movl    $(boot_physical_pointers - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    %eax, (%edi)
        movl    %eax, 8 * PHYSICAL_MAP_ENTRY(%edi)
        movl    $(boot_heap_pointers - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    %eax, 8 * HEAP_ENTRY(%edi)
        movl    $(boot_image_pointers - KERNEL_IMAGE_BASE + TABLE_FLAGS), %eax
        movl    %eax, 8 * IMAGE_ENTRY(%edi)

        # long mode, with SSE (ADR 0069, decision 5) and syscall
        movl    %cr4, %eax
        orl     $(CR4_PAE | CR4_OSFXSR | CR4_OSXMMEXCPT), %eax
        movl    %eax, %cr4

        movl    $(boot_page_directory - KERNEL_IMAGE_BASE), %eax
        movl    %eax, %cr3

        movl    $MSR_EFER, %ecx
        rdmsr
        orl     $(EFER_LME | EFER_SCE), %eax
        wrmsr

        movl    %cr0, %eax
        andl    $(~CR0_EM & 0xFFFFFFFF), %eax
        orl     $(CR0_PG | CR0_MP), %eax
        movl    %eax, %cr0

        lgdt    boot_gdt_pointer - KERNEL_IMAGE_BASE
        ljmp    $KERNEL_CS, $(long_mode_entry - KERNEL_IMAGE_BASE)

no_long_mode:
        movl    $(no_long_mode_text - KERNEL_IMAGE_BASE), %esi
        movl    $0xB8000, %edi
1:      movb    (%esi), %al
        testb   %al, %al
        jz      2f
        movb    %al, (%edi)
        movb    $0x4F, 1(%edi)
        incl    %esi
        addl    $2, %edi
        jmp     1b
2:      cli
3:      hlt
        jmp     3b

        .code64

long_mode_entry:                        # still in the identity map
        movw    $KERNEL_DS, %ax
        movw    %ax, %ds
        movw    %ax, %es
        movw    %ax, %ss
        movw    %ax, %fs
        movw    %ax, %gs
        movabsq $relocated_start, %rax
        jmp     *%rax

relocated_start:                        # now at the kernel's own addresses
        movq    $(stack + STACKSIZE), %rsp

        movq    $_ld_start, %rax        # save our start and end locations
        movq    %rax, _kmem_base(%rip)
        movq    $_ld_end, %rax
        movq    %rax, _kmem_bound(%rip)

        call    create_gdt
        lgdt    global_gdt_pointer(%rip)

        pushq   $KERNEL_CS              # reload CS from the new GDT
        leaq    1f(%rip), %rax
        pushq   %rax
        lretq
1:      movw    $KERNEL_DS, %ax
        movw    %ax, %ds
        movw    %ax, %es
        movw    %ax, %ss
        movw    %ax, %fs
        movw    %ax, %gs

        xorl    %eax, %eax
        lldt    %ax

        movw    $TSS_SELECTOR, %ax
        ltr     %ax

        call    create_boot_interrupt_table
        lidt    global_irq_pointer(%rip)

        call    initialise_pic

        # syscall and sysret (ADR 0069, decision 3); the entry is in mp.s
        movl    $MSR_STAR, %ecx
        xorl    %eax, %eax
        movl    $((SYSRET_BASE << 16) | KERNEL_CS), %edx
        wrmsr

        movl    $MSR_LSTAR, %ecx
        movq    $system_call, %rax
        movq    %rax, %rdx
        shrq    $32, %rdx
        wrmsr

        movl    $MSR_FMASK, %ecx
        movl    $SYSCALL_FLAGS_MASK, %eax
        xorl    %edx, %edx
        wrmsr

        # set clock interrupt rate ~ 100/s
        # this should go into clock module
        movb    $0x36, %al
        outb    %al, $0x43
        movb    $0x9C, %al
        outb    %al, $0x40
        movb    $0x2E, %al
        outb    %al, $0x40

        movq    $(stack + STACKSIZE), %rsp
        movq    %rsp, kernel_stack_top(%rip)

        call    kernel_main
        jmp     continue                # schedule our first process
