with Rose.Boot.Console;

package body Rose.Kernel.Arch is

   procedure Show_Iret_Stack
     (EIP, CS, PSW, ESP, SS : Rose.Words.Word_32);
   pragma Export (C, Show_Iret_Stack, "show_iret_stack");

   procedure Show_Irq_Stack
     (IRQ, EIP, CS, PSW, ESP, SS : Rose.Words.Word_32);
   pragma Export (C, Show_Irq_Stack, "show_irq_stack");

   procedure Show_Saved_Registers
     (GSFS, ESDS, EDI, ESI : Rose.Words.Word_32;
      EBP, ESP             : Rose.Words.Word_32;
      EAX, ECX, EDX, EBX   : Rose.Words.Word_32);
   pragma Export (C, Show_Saved_Registers, "show_saved_registers");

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
        (GS  => Word_16 (Data_Segment or Privilege_Level),
         FS  => Word_16 (Data_Segment or Privilege_Level),
         ES  => Word_16 (Data_Segment or Privilege_Level),
         DS  => Word_16 (Data_Segment or Privilege_Level),
         EDI => 0,
         ESI => 0,
         EBP => 0,
         XSP => Word_32 (Start_SP),
         EBX => 0,
         EDX => 0,
         ECX => 0,
         EAX => 0,
         EIP => Word_32 (Start_IP),
         CS  => Word_32 (Code_Segment or Privilege_Level),
         PSW => Word_32 (Start_Flags),
         ESP => Word_32 (Start_SP),
         SS  => Word_32 (Data_Segment or Privilege_Level));
   end Process_Stack_Frame;

   -------------------
   -- Put_Registers --
   -------------------

   procedure Put_Registers (Frame : Stack_Frame) is
      use Rose.Boot.Console;
   begin
      Put ("  gs:");
      Put (Word_8 (Frame.GS));
      Put (" fs:");
      Put (Word_8 (Frame.FS));
      Put (" es:");
      Put (Word_8 (Frame.ES));
      Put (" ds:");
      Put (Word_8 (Frame.DS));
      Put (" edi:");
      Put (Frame.EDI);
      Put (" esi:");
      Put (Frame.ESI);
      Put (" ebp:");
      Put (Frame.EBP);
      New_Line;
      Put (" edx:");
      Put (Frame.EDX);
      Put (" ecx:");
      Put (Frame.ECX);
      Put (" ebx:");
      Put (Frame.EBX);
      Put (" eax:");
      Put (Frame.EAX);
      New_Line;
      Put (" eip:");
      Put (Frame.EIP);
      Put ("  cs:");
      Put (Frame.CS);
      Put (" psw:");
      Put (Frame.PSW);
      Put (" esp:");
      Put (Frame.ESP);
      Put ("  ss:");
      Put (Frame.SS);
      New_Line;
   end Put_Registers;

   -------------------------
   -- Restart_System_Call --
   -------------------------

   procedure Restart_System_Call (Frame : in out Stack_Frame) is
   begin
      --  The system call page pushed three words before entering the
      --  kernel, and starts at FFFF_0000.

      Frame.EIP := 16#FFFF_0000#;
      Frame.ESP := Frame.ESP + 12;
   end Restart_System_Call;

   ---------------------
   -- Show_Iret_Stack --
   ---------------------

   procedure Show_Iret_Stack
     (EIP, CS, PSW, ESP, SS : Rose.Words.Word_32)
   is
      use Rose.Boot.Console;
   begin
      Put ("EIP ");
      Put (EIP);
      Put (" CS ");
      Put (CS);
      Put (" PSW ");
      Put (PSW);
      Put (" ESP ");
      Put (ESP);
      Put (" SS ");
      Put (SS);
      New_Line;
   end Show_Iret_Stack;

   --------------------
   -- Show_Irq_Stack --
   --------------------

   procedure Show_Irq_Stack
     (IRQ, EIP, CS, PSW, ESP, SS : Rose.Words.Word_32)
   is
      use Rose.Boot.Console;
   begin
      Put ("IRQ ");
      Put (IRQ);
      Put (" EIP ");
      Put (EIP);
      Put (" CS ");
      Put (CS);
      Put (" PSW ");
      Put (PSW);
      Put (" ESP ");
      Put (ESP);
      Put (" SS ");
      Put (SS);
      New_Line;
   end Show_Irq_Stack;

   --------------------------
   -- Show_Saved_Registers --
   --------------------------

   procedure Show_Saved_Registers
     (GSFS, ESDS, EDI, ESI : Rose.Words.Word_32;
      EBP, ESP             : Rose.Words.Word_32;
      EAX, ECX, EDX, EBX   : Rose.Words.Word_32)
   is
      use Rose.Boot.Console;
   begin
      Put ("GSFS ");
      Put (GSFS);
      Put (" ESDS ");
      Put (ESDS);
      Put (" EDI ");
      Put (EDI);
      Put (" ESI ");
      Put (ESI);
      New_Line;
      Put (" EBP ");
      Put (EBP);
      Put (" ESP ");
      Put (ESP);
      New_Line;
      Put ("EAX ");
      Put (EAX);
      Put (" ECX ");
      Put (ECX);
      Put (" EDX ");
      Put (EDX);
      Put (" EBX ");
      Put (EBX);
      New_Line;
   end Show_Saved_Registers;

end Rose.Kernel.Arch;
