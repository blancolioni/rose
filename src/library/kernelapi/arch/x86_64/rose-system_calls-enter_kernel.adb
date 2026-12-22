with System.Machine_Code;               use System.Machine_Code;

separate (Rose.System_Calls)
procedure Enter_Kernel
  (Item : aliased in out Rose.Invocation.Invocation_Record)
is
begin
   --  The system call page, at 16#FFFF_0000#, takes the record's address
   --  in RDI, and returns with ret (#186). It is more than 2 GB above this
   --  code, so the call goes through a register. The kernel gives back
   --  every register but RCX and R11, which syscall uses, so RAX, which
   --  holds the page's address, is the only other one changed. The call
   --  steps over the red zone, where the compiler may keep data below RSP.

   Asm ("sub $128, %%rsp" & ASCII.LF & ASCII.HT
        & "mov $0xffff0000, %%eax" & ASCII.LF & ASCII.HT
        & "call *%%rax" & ASCII.LF & ASCII.HT
        & "add $128, %%rsp",
        Inputs   => System.Address'Asm_Input ("D", Item'Address),
        Clobber  => "rax,rcx,r11,memory,cc",
        Volatile => True);
end Enter_Kernel;
