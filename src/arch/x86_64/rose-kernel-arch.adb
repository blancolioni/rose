with Rose.Boot.Console;

package body Rose.Kernel.Arch is

   System_Call_Page_Bytes : constant := 0;
   --  What the system call page pushes on the process's stack before it
   --  executes syscall: nothing, since syscall keeps the return address
   --  in RCX (#186). Keep it in step with the page in mp.s.

   -------------------------
   -- Process_Stack_Frame --
   -------------------------

   function Process_Stack_Frame
     (Start_IP        : Word;
      Start_SP        : Word := Process_Stack_Bound;
      Start_Flags     : Word := 16#0000_0200#;
      Code_Segment    : Word := Rose.Arch.User_CS;
      Data_Segment    : Word := Rose.Arch.User_DS;
      Privilege_Level : Word := 3)
      return Stack_Frame
   is
   begin
      return Stack_Frame'
        (RIP    => Start_IP,
         CS     => Code_Segment or Privilege_Level,
         RFLAGS => Start_Flags,
         RSP    => Start_SP,
         SS     => Data_Segment or Privilege_Level,
         others => 0);
   end Process_Stack_Frame;

   -------------------
   -- Put_Registers --
   -------------------

   procedure Put_Registers (Frame : Stack_Frame) is
      use Rose.Boot.Console;
   begin
      Put (" rax:");
      Put (Frame.RAX);
      Put (" rcx:");
      Put (Frame.RCX);
      Put (" rdx:");
      Put (Frame.RDX);
      Put (" rbx:");
      Put (Frame.RBX);
      New_Line;
      Put (" rbp:");
      Put (Frame.RBP);
      Put (" rsi:");
      Put (Frame.RSI);
      Put (" rdi:");
      Put (Frame.RDI);
      New_Line;
      Put ("  r8:");
      Put (Frame.R8);
      Put ("  r9:");
      Put (Frame.R9);
      Put (" r10:");
      Put (Frame.R10);
      Put (" r11:");
      Put (Frame.R11);
      New_Line;
      Put (" r12:");
      Put (Frame.R12);
      Put (" r13:");
      Put (Frame.R13);
      Put (" r14:");
      Put (Frame.R14);
      Put (" r15:");
      Put (Frame.R15);
      New_Line;
      Put (" rip:");
      Put (Frame.RIP);
      Put ("  cs:");
      Put (Frame.CS);
      Put (" rflags:");
      Put (Frame.RFLAGS);
      Put (" rsp:");
      Put (Frame.RSP);
      Put ("  ss:");
      Put (Frame.SS);
      New_Line;
   end Put_Registers;

   -------------------------
   -- Restart_System_Call --
   -------------------------

   procedure Restart_System_Call (Frame : in out Stack_Frame) is
   begin
      Frame.RIP := 16#FFFF_0000#;
      Frame.RSP := Frame.RSP + System_Call_Page_Bytes;
   end Restart_System_Call;

end Rose.Kernel.Arch;
