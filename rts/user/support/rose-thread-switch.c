/* The switch between user-level threads (ADR 0043, section 6; #1069).

   void rose_thread_switch (void **from, void *to)

   Saves the registers that the calling convention keeps across a call
   (ebp, ebx, esi and edi on i686; rbp, rbx and r12 to r15 on x86_64),
   and the x87 control word and MXCSR, on the current stack, stores the
   stack pointer in *from, and loads the state that a switch away from
   the thread whose stack pointer is to saved there, returning as that
   switch did. A new thread's stack is laid out as if it had switched
   away, returning into its start routine (Rose.Threads.New_Stack).

   Threads switch only at calls before preemption (#1070), so nothing
   else needs to be saved: the caller of the switch has saved the rest
   as the calling convention asks.

   Each architecture's Rose.Threads.New_Stack lays out a new thread's
   stack to match (src/library/kernelapi/arch). The x86_64 switch is
   #1765's. */

#if defined(__i386__)

__asm__ (
    "    .text\n"
    "    .globl rose_thread_switch\n"
    "    .type rose_thread_switch, @function\n"
    "rose_thread_switch:\n"
    "    movl 4(%esp), %eax\n"
    "    movl 8(%esp), %edx\n"
    "    pushl %ebp\n"
    "    pushl %ebx\n"
    "    pushl %esi\n"
    "    pushl %edi\n"
    "    subl $8, %esp\n"
    "    fnstcw (%esp)\n"
    "    stmxcsr 4(%esp)\n"
    "    movl %esp, (%eax)\n"
    "    movl %edx, %esp\n"
    "    ldmxcsr 4(%esp)\n"
    "    fldcw (%esp)\n"
    "    addl $8, %esp\n"
    "    popl %edi\n"
    "    popl %esi\n"
    "    popl %ebx\n"
    "    popl %ebp\n"
    "    ret\n"
    "    .size rose_thread_switch, .-rose_thread_switch\n");

#elif defined(__x86_64__)

__asm__ (
    "    .text\n"
    "    .globl rose_thread_switch\n"
    "    .type rose_thread_switch, @function\n"
    "rose_thread_switch:\n"
    "    pushq %rbp\n"
    "    pushq %rbx\n"
    "    pushq %r12\n"
    "    pushq %r13\n"
    "    pushq %r14\n"
    "    pushq %r15\n"
    "    subq $8, %rsp\n"
    "    fnstcw (%rsp)\n"
    "    stmxcsr 4(%rsp)\n"
    "    movq %rsp, (%rdi)\n"
    "    movq %rsi, %rsp\n"
    "    ldmxcsr 4(%rsp)\n"
    "    fldcw (%rsp)\n"
    "    addq $8, %rsp\n"
    "    popq %r15\n"
    "    popq %r14\n"
    "    popq %r13\n"
    "    popq %r12\n"
    "    popq %rbx\n"
    "    popq %rbp\n"
    "    ret\n"
    "    .size rose_thread_switch, .-rose_thread_switch\n");

#endif
