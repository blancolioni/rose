/* The switch between user-level threads (ADR 0043, section 6; #1069).

   void rose_thread_switch (void **from, void *to)

   Saves the registers that the calling convention keeps across a call,
   and the x87 control word and MXCSR, on the current stack, stores the
   stack pointer in *from, and loads the state that a switch away from
   the thread whose stack pointer is to saved there, returning as that
   switch did. A new thread's stack is laid out as if it had switched
   away, returning into its start routine (Rose.Threads.New_Stack).

   Threads switch only at calls before preemption (#1070), so nothing
   else needs to be saved: the caller of the switch has saved the rest
   as the calling convention asks.

   The x86_64 switch comes with the x86_64 userland RTS (#1765). */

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

#endif
