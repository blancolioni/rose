#  x86_64 exception, interrupt and system call entry (#186, ADR 0069).
#
#  The kernel's way in and out of a process:
#
#  - An exception or interrupt from user mode arrives on interrupt_stack,
#    the TSS's RSP0 (Rose.Arch.GDT). The entry saves the general
#    registers below the processor's frame, in the layout of
#    Rose.Kernel.Arch.Stack_Frame, copies the whole frame to the current
#    process's entry, and goes on with the kernel's own stack.
#  - A system call arrives by syscall (decision 3), from the system call
#    page at 16#FFFF_0000#, with the invocation record's address in RDI.
#    syscall leaves the return address in RCX and the flags in R11, and
#    doesn't change stacks: the entry saves every register in the
#    process's Stack_Frame itself, and moves to the kernel's stack.
#  - continue returns to the process that the kernel chose, with sysretq
#    if it made a system call, or iretq if it was interrupted.

.set END_OF_INT, 0x20
.set INT_CTL_MASTER, 0x20
.set INT_CTL_SLAVE, 0xA0
.set OCW3_READ_IRR, 0x0A
.set OCW3_READ_ISR, 0x0B

.set DIVIDE_VECTOR,              0x00
.set DEBUG_VECTOR,               0x01
.set NMI_VECTOR,                 0x02
.set BREAKPOINT_VECTOR,          0x03
.set OVERFLOW_VECTOR,            0x04
.set BOUND_VECTOR,               0x05
.set INVALID_OPCODE_VECTOR,      0x06
.set NO_DEVICE_VECTOR,           0x07
.set DOUBLE_FAULT_VECTOR,        0x08
.set SEGMENT_OVERRUN_VECTOR,     0x09
.set INVALID_TSS_VECTOR,         0x0A
.set SEGMENT_NOT_PRESENT_VECTOR, 0x0B
.set STACK_FAULT_VECTOR,         0x0C
.set PROTECTION_FAULT_VECTOR,    0x0D
.set PAGE_FAULT_VECTOR,          0x0E
.set RESERVED_15_VECTOR,         0x0F

.global divide_exception, debug_exception, nmi_exception, breakpoint_exception
.global overflow_exception, bound_exception, invalid_opcode_exception, no_device_exception
.global double_fault_exception, segment_overrun_exception, invalid_tss_exception, segment_not_present_exception
.global stack_fault_exception, protection_fault_exception, page_fault_exception
.global reserved_15_exception

# The invocation record, Rose.Invocation.Invocation_Record (#892). The
# kernel copies in the first 8 bytes (the control word and the cap) and
# what the control word says was sent, and copies out the header and what
# was sent. The bit positions are fixed by the representation clause of
# Control_Word. The offsets below are checked against Rose.Invocation's
# before this file is assembled (scripts/check-invocation-offsets, #189).
.set INVOKE_HEADER_WORDS, 3        # Control .. Identifier and Unused
.set INVOKE_DATA, 24               # Data, Max_Parameter_Words words
.set INVOKE_CAPS, 88               # Caps, Max_Capabilities 32-bit slots
.set INVOKE_BUFFER, 104            # Buffer_Address, then Buffer_Length

.set WRITABLE_BUFFER_BIT, 1 << 0   # Flags (Writable_Buffer)
.set SEND_BUFFER_BIT, 1 << 1       # Flags (Send_Buffer)
.set SEND_WORDS_BIT, 1 << 9        # Flags (Send_Words)
.set SEND_CAPS_BIT, 1 << 11        # Flags (Send_Caps)
.set LAST_SENT_WORD_SHIFT, 17      # Last_Sent_Word, 3 bits
.set LAST_SENT_CAP_SHIFT, 23       # Last_Sent_Cap, 2 bits

# A process's entry, Rose.Kernel.Processes.Kernel_Process_Entry: its
# Stack_Frame, whose layout the x86_64 Rose.Kernel.Arch fixes, then its
# Directory_Page.
.set Process_RAX, 0
.set Process_RCX, 8
.set Process_RDX, 16
.set Process_RBX, 24
.set Process_RBP, 32
.set Process_RSI, 40
.set Process_RDI, 48
.set Process_R8, 56
.set Process_R9, 64
.set Process_R10, 72
.set Process_R11, 80
.set Process_R12, 88
.set Process_R13, 96
.set Process_R14, 104
.set Process_R15, 112
.set Process_RIP, 120
.set Process_CS, 128
.set Process_RFLAGS, 136
.set Process_RSP, 144
.set Process_SS, 152
.set Process_Frame_Bytes, 160
.set Process_Directory_Page, 160

# Segment selectors (Rose.Arch). The kernel needs no data segment in
# 64-bit mode, but a process gets the user selector in each, as on i686
# (#1031), so that it never runs with the kernel's.
.set USER_CODE_SELECTOR, 0x23      # User_CS (32), RPL 3
.set USER_DATA_SELECTOR, 0x1B      # User_DS (24), RPL 3
.set INTERRUPT_FLAG, 0x200

    .global kernel_stack_top
    .global system_call
    .global continue
    .global idle
    .extern invoke_reply

.data
    .align 8
kernel_stack_top:
    .quad 0
system_call_rsp:                   # the process's RSP, while system_call saves it
    .quad 0
.text

# Copy the data words, caps and buffer that the control word in %edx says
# were sent, from the record at %rbx to the record at %rax. Uses %rcx,
# %rsi and %rdi; the direction flag must be clear.
.macro copy_sent_items
    test    $SEND_WORDS_BIT, %edx
    jz      .Lno_words\@
    mov     %edx, %ecx
    shr     $LAST_SENT_WORD_SHIFT, %ecx
    and     $7, %ecx
    inc     %ecx
    lea     INVOKE_DATA(%rbx), %rsi
    lea     INVOKE_DATA(%rax), %rdi
    rep movsq
.Lno_words\@:
    test    $SEND_CAPS_BIT, %edx
    jz      .Lno_caps\@
    mov     %edx, %ecx
    shr     $LAST_SENT_CAP_SHIFT, %ecx
    and     $3, %ecx
    inc     %ecx
    lea     INVOKE_CAPS(%rbx), %rsi
    lea     INVOKE_CAPS(%rax), %rdi
    rep movsl
.Lno_caps\@:
    test    $(SEND_BUFFER_BIT | WRITABLE_BUFFER_BIT), %edx
    jz      .Lno_buffer\@
    mov     INVOKE_BUFFER(%rbx), %rcx
    mov     %rcx, INVOKE_BUFFER(%rax)
    mov     INVOKE_BUFFER + 8(%rbx), %rcx
    mov     %rcx, INVOKE_BUFFER + 8(%rax)
.Lno_buffer\@:
.endm

# Load the user data selector into every data segment register, using
# %ax. Loading FS and GS also clears their bases.
.macro load_user_segments
    mov     $USER_DATA_SELECTOR, %ax
    mov     %ax, %ds
    mov     %ax, %es
    mov     %ax, %fs
    mov     %ax, %gs
.endm

# Push the general registers below the processor's frame, so that the
# stack holds a Stack_Frame: R15 first, RAX last.
.macro save_registers
    push    %r15
    push    %r14
    push    %r13
    push    %r12
    push    %r11
    push    %r10
    push    %r9
    push    %r8
    push    %rdi
    push    %rsi
    push    %rbp
    push    %rbx
    push    %rdx
    push    %rcx
    push    %rax
.endm

.macro restore_registers
    pop     %rax
    pop     %rcx
    pop     %rdx
    pop     %rbx
    pop     %rbp
    pop     %rsi
    pop     %rdi
    pop     %r8
    pop     %r9
    pop     %r10
    pop     %r11
    pop     %r12
    pop     %r13
    pop     %r14
    pop     %r15
.endm

# Save the interrupted context. From user mode, the frame goes to the
# current process's Stack_Frame. Then the kernel's stack.
.macro save_process_context
    cld
    save_registers
    movl    $0, interrupted_from_user(%rip)
    testl   $3, Process_CS(%rsp)         # CPL of saved CS: 0 = kernel, 3 = user
    jz      1f                           # from the kernel: no process to update

    movl    $1, interrupted_from_user(%rip)  # the handler can't see the CPL once the kernel stack is back
    mov     current_process_ptr(%rip), %rdi  # destination: process Stack_Frame
    mov     %rsp, %rsi                       # source: registers and processor frame
    mov     $(Process_Frame_Bytes / 8), %ecx
    rep movsq
1:
    mov     kernel_stack_top(%rip), %rsp
.endm

.macro hwint_master irq, label
.global \label
\label :
    save_process_context
    mov     $(\irq + 32), %edi
    call    handle_interrupt
    movb    $(END_OF_INT), %al
    outb    $(INT_CTL_MASTER)
    jmp     continue
.endm

hwint_master 0, hwint0

hwint_master 1, hwint1

hwint_master 2, hwint2

hwint_master 3, hwint3

hwint_master 4, hwint4

hwint_master 5, hwint5

hwint_master 6, hwint6

hwint_master 7, hwint7_dispatch

.macro hwint_slave irq, label
.global \label
\label :
    save_process_context
    mov     $(\irq + 32), %edi
    call    handle_interrupt
    movb    $(END_OF_INT), %al
    outb    $(INT_CTL_MASTER)
    outb    $(INT_CTL_SLAVE)
    jmp     continue
.endm

hwint_slave 8, hwint8

hwint_slave 9, hwint9

hwint_slave 10, hwint10

hwint_slave 11, hwint11

hwint_slave 12, hwint12

hwint_slave 13, hwint13

hwint_slave 14, hwint14

hwint_slave 15, hwint15_dispatch

# A spurious IRQ 7 or 15: the PIC raised the vector, but the line dropped
# before the CPU acknowledged it, so its in-service bit is clear (#918).
# It goes no further, and the PIC that raised it gets no EOI, which would
# end whatever interrupt it really has in service. For IRQ 15, the master
# did see IRQ 2, so it gets one. A real IRQ 7 or 15 goes to its stub.

.global hwint7
hwint7:
    push    %rax
    movb    $(OCW3_READ_ISR), %al
    outb    $(INT_CTL_MASTER)
    inb     $(INT_CTL_MASTER)
    movb    %al, %ah
    movb    $(OCW3_READ_IRR), %al       # put the read register back
    outb    $(INT_CTL_MASTER)
    testb   $0x80, %ah
    pop     %rax                        # pop leaves the flags alone
    jnz     hwint7_dispatch
    iretq

.global hwint15
hwint15:
    push    %rax
    movb    $(OCW3_READ_ISR), %al
    outb    $(INT_CTL_SLAVE)
    inb     $(INT_CTL_SLAVE)
    movb    %al, %ah
    movb    $(OCW3_READ_IRR), %al
    outb    $(INT_CTL_SLAVE)
    testb   $0x80, %ah
    jnz     1f
    movb    $(END_OF_INT), %al
    outb    $(INT_CTL_MASTER)
    pop     %rax
    iretq
1:
    pop     %rax
    jmp     hwint15_dispatch

.data
    .align 8
exception_code:
    .quad 0

exception_number:
    .quad 0

.global page_fault_address
page_fault_address:
    .quad 0

.global interrupted_from_user
interrupted_from_user:
    .long 0

.text

divide_exception:
    pushq   $DIVIDE_VECTOR
    jmp     cpu_exception

debug_exception:
    pushq   $DEBUG_VECTOR
    jmp     cpu_exception

nmi_exception:
    pushq   $NMI_VECTOR
    jmp     cpu_exception

breakpoint_exception:
    pushq   $BREAKPOINT_VECTOR
    jmp     cpu_exception

overflow_exception:
    pushq   $OVERFLOW_VECTOR
    jmp     cpu_exception

bound_exception:
    pushq   $BOUND_VECTOR
    jmp     cpu_exception

invalid_opcode_exception:
    pushq   $INVALID_OPCODE_VECTOR
    jmp     cpu_exception

no_device_exception:
    pushq   $NO_DEVICE_VECTOR
    jmp     cpu_exception

double_fault_exception:
    pushq   $DOUBLE_FAULT_VECTOR
    jmp     cpu_exception_code

segment_overrun_exception:
    pushq   $SEGMENT_OVERRUN_VECTOR
    jmp     cpu_exception

invalid_tss_exception:
    pushq   $INVALID_TSS_VECTOR
    jmp     cpu_exception_code

segment_not_present_exception:
    pushq   $SEGMENT_NOT_PRESENT_VECTOR
    jmp     cpu_exception_code

stack_fault_exception:
    pushq   $STACK_FAULT_VECTOR
    jmp     cpu_exception_code

protection_fault_exception:
    pushq   $PROTECTION_FAULT_VECTOR
    jmp     cpu_exception_code

page_fault_exception:
    push    %rax
    mov     %cr2, %rax
    mov     %rax, page_fault_address(%rip)
    pop     %rax
    pushq   $PAGE_FAULT_VECTOR
    jmp     cpu_exception_code

reserved_15_exception:
    pushq   $RESERVED_15_VECTOR
    jmp     cpu_exception

.global cpu_exception

cpu_exception:
    # an exception with no error code: the processor's frame is next
    movq    $0, exception_code(%rip)
    popq    exception_number(%rip)
    jmp     cpu_exception_common

.global cpu_exception_code

cpu_exception_code:
    # an exception with an error code, between the vector and the frame
    popq    exception_number(%rip)
    popq    exception_code(%rip)

cpu_exception_common:
    save_process_context
    mov     exception_number(%rip), %edi
    mov     exception_code(%rip), %esi
    call    exception_handler
    jmp     continue

system_call:
    # The process's registers, but RCX (its RIP) and R11 (its RFLAGS),
    # are as Enter_Kernel left them, and RSP is still its stack.
    mov     %rsp, system_call_rsp(%rip)
    mov     kernel_stack_top(%rip), %rsp
    push    %rbp
    mov     current_process_ptr(%rip), %rbp
    mov     %rax, Process_RAX(%rbp)
    mov     %rcx, Process_RCX(%rbp)
    mov     %rdx, Process_RDX(%rbp)
    mov     %rbx, Process_RBX(%rbp)
    pop     %rax
    mov     %rax, Process_RBP(%rbp)
    mov     %rsi, Process_RSI(%rbp)
    mov     %rdi, Process_RDI(%rbp)
    mov     %r8, Process_R8(%rbp)
    mov     %r9, Process_R9(%rbp)
    mov     %r10, Process_R10(%rbp)
    mov     %r11, Process_R11(%rbp)
    mov     %r12, Process_R12(%rbp)
    mov     %r13, Process_R13(%rbp)
    mov     %r14, Process_R14(%rbp)
    mov     %r15, Process_R15(%rbp)
    mov     %rcx, Process_RIP(%rbp)            # syscall put the return address in RCX
    or      $INTERRUPT_FLAG, %r11              # interrupts on when it returns
    mov     %r11, Process_RFLAGS(%rbp)         # and the flags in R11
    mov     system_call_rsp(%rip), %rax
    mov     %rax, Process_RSP(%rbp)
    movq    $USER_CODE_SELECTOR, Process_CS(%rbp)  # so that iretq can return
    movq    $USER_DATA_SELECTOR, Process_SS(%rbp)  # there too, after a restart

    mov     Process_RDI(%rbp), %rdi            # check the caller's record first
    call    is_valid_invocation_record
    test    %eax, %eax
    jnz     2f
    mov     Process_RDI(%rbp), %rdi            # not mapped user memory: fault the
    call    fault_invocation_record            # caller, and run the next process
    jmp     continue
2:
    mov     Process_RDI(%rbp), %rbx            # copy in from the caller's record
    lea     invocation_record(%rip), %rax
    cld                                        # the caller's direction flag is unknown
    mov     (%rbx), %rdx                       # the control word, and the cap; the
    mov     %rdx, (%rax)                       # kernel never reads the caller's
                                               # Reply_Cap, Endpoint or Identifier
    copy_sent_items

    lea     invocation_record(%rip), %rdi
    call    invoke_capability

continue:
    cmpl    $0, idle_state(%rip)
    jnz     idle                               # nonzero: nothing to run
    mov     current_process_ptr(%rip), %rbp    # may or may not be the same process

    cmp     fpu_owner_ptr(%rip), %rbp          # does it own the FPU and SSE state?
    je      1f
    mov     %cr0, %rax                         # if not, set TS, so that its first FPU or
    or      $0x08, %rax                        # SSE instruction switches the state
    mov     %rax, %cr0
    jmp     2f
1:  clts
2:
    mov     Process_Directory_Page(%rbp), %rax # its page directory, unless that is
    mov     %cr3, %rdx                         # the one there already
    cmp     %rax, %rdx
    je      3f
    mov     %rax, %cr3
3:

    cmpl    $0, interrupt_resume(%rip)         # was this process interrupted?
    jnz     rti_continue                       # if so, return with iretq

    cmpl    $0, invoke_reply(%rip)             # are we sending a reply to their invocation?
    jz      no_reply_continue                  # if not, skip invocation record copy

    mov     Process_RDI(%rbp), %rax            # its RDI had the address of its record
    lea     invocation_record(%rip), %rbx
    mov     %rbx, %rsi
    mov     %rax, %rdi
    mov     $INVOKE_HEADER_WORDS, %ecx
    cld                                        # an interrupted process may have set it
    rep movsq                                  # the header, which the kernel wrote
    mov     (%rbx), %edx
    copy_sent_items

no_reply_continue:
    load_user_segments                         # sysretq loads only CS and SS
    mov     Process_RAX(%rbp), %rax
    mov     Process_RDX(%rbp), %rdx
    mov     Process_RBX(%rbp), %rbx
    mov     Process_RSI(%rbp), %rsi
    mov     Process_RDI(%rbp), %rdi
    mov     Process_R8(%rbp), %r8
    mov     Process_R9(%rbp), %r9
    mov     Process_R10(%rbp), %r10
    mov     Process_R12(%rbp), %r12
    mov     Process_R13(%rbp), %r13
    mov     Process_R14(%rbp), %r14
    mov     Process_R15(%rbp), %r15
    mov     Process_RIP(%rbp), %rcx            # sysretq returns to RCX, with the flags
    mov     Process_RFLAGS(%rbp), %r11         # in R11
    mov     Process_RSP(%rbp), %rsp
    mov     Process_RBP(%rbp), %rbp
    sysretq

rti_continue:
    mov     current_process_ptr(%rip), %rsp
    testl   $3, Process_CS(%rsp)               # back to user mode?
    jz      1f
    load_user_segments
1:
    restore_registers
    iretq

idle:
    sti
    hlt
    cli
    jmp     idle


# page for system calls: mapped at 16#FFFF_0000# in every process.
# Enter_Kernel calls it with the record's address in RDI. syscall keeps
# the return address in RCX, so nothing is pushed on the process's stack
# (Rose.Kernel.Arch.System_Call_Page_Bytes), and a restarted call starts
# again at the syscall.

.align 0x1000
.global system_call_entry
system_call_entry:
    syscall
    ret

.align 0x1000
