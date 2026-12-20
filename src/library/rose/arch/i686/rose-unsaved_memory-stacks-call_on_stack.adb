with Interfaces;
with System.Machine_Code;

separate (Rose.Unsaved_Memory.Stacks)
procedure Call_On_Stack (Frame : in out Call_Frame) is
   use System.Machine_Code;
   Done : Interfaces.Unsigned_32;
   pragma Warnings (Off, Done);
   --  Only there because eax holds the frame's address and Run may
   --  change it.
begin
   --  Keep the caller's stack pointer in esi, which Run keeps as it is
   --  (it is callee-saved), move to the new stack, aligned for the call
   --  as the i386 System V ABI asks, call Run with the frame, and move
   --  back.

   Asm ("movl %%esp, %%esi" & ASCII.LF & ASCII.HT
        & "movl 8(%%eax), %%esp" & ASCII.LF & ASCII.HT
        & "andl $-16, %%esp" & ASCII.LF & ASCII.HT
        & "subl $12, %%esp" & ASCII.LF & ASCII.HT
        & "pushl 4(%%eax)" & ASCII.LF & ASCII.HT
        & "call *(%%eax)" & ASCII.LF & ASCII.HT
        & "movl %%esi, %%esp",
        Outputs  => Interfaces.Unsigned_32'Asm_Output ("=a", Done),
        Inputs   => System.Address'Asm_Input ("0", Frame'Address),
        Clobber  => "ecx, edx, esi, memory, cc",
        Volatile => True);
end Call_On_Stack;
