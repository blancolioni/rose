with System.Machine_Code;

separate (Rose.Unsaved_Memory.Stacks)
procedure Call_On_Stack (Frame : in out Call_Frame) is
   use System.Machine_Code;
   Done : System.Address;
   pragma Warnings (Off, Done);
   --  Only there because rdi holds the frame's address and Run may
   --  change it.
begin
   --  Keep the caller's stack pointer in rbx, which Run keeps as it is
   --  (it is callee-saved), move to the new stack, aligned for the call
   --  as the x86-64 System V ABI asks (16 bytes at the call, so that
   --  Run starts with its return address 8 bytes below a multiple of
   --  16), call Run with the frame, and move back.
   --
   --  Nothing is written below the caller's stack pointer, so its red
   --  zone is kept. Run may change every register the ABI lets a callee
   --  change, the SSE registers included, so they are all clobbered.

   Asm ("movq %%rsp, %%rbx" & ASCII.LF & ASCII.HT
        & "movq 16(%%rdi), %%rsp" & ASCII.LF & ASCII.HT
        & "andq $-16, %%rsp" & ASCII.LF & ASCII.HT
        & "movq (%%rdi), %%rax" & ASCII.LF & ASCII.HT
        & "movq 8(%%rdi), %%rdi" & ASCII.LF & ASCII.HT
        & "call *%%rax" & ASCII.LF & ASCII.HT
        & "movq %%rbx, %%rsp",
        Outputs  => System.Address'Asm_Output ("=D", Done),
        Inputs   => System.Address'Asm_Input ("0", Frame'Address),
        Clobber  => "rax, rbx, rcx, rdx, rsi, r8, r9, r10, r11, "
                    & "xmm0, xmm1, xmm2, xmm3, xmm4, xmm5, xmm6, xmm7, "
                    & "xmm8, xmm9, xmm10, xmm11, xmm12, xmm13, xmm14, "
                    & "xmm15, memory, cc",
        Volatile => True);
end Call_On_Stack;
