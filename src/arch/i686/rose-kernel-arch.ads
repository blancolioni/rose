with Rose.Addresses;
with Rose.Arch;
with Rose.Words;                       use Rose.Words;

package Rose.Kernel.Arch is

   type Stack_Frame is
      record
         GS  : Word_16;
         FS  : Word_16;
         ES  : Word_16;
         DS  : Word_16;
         EDI : Word_32;
         ESI : Word_32;
         EBP : Word_32;
         XSP : Word_32;
         EBX : Word_32;
         EDX : Word_32;
         ECX : Word_32;
         EAX : Word_32;
         EIP : Word_32;      --  last register pushed by hardware
         CS  : Word_32;
         PSW : Word_32;
         ESP : Word_32;
         SS  : Word_32;
      end record
   with Pack, Size => 15 * 32;

   type FPU_State is array (1 .. 512) of Word_8;
   --  A process's FPU and SSE registers, as FXSAVE writes them.

   function Process_Stack_Frame
     (Start_IP        : Word;
      Start_SP        : Word := Process_Stack_Bound;
      Start_Flags     : Word := 16#0000_0200#;
      Code_Segment    : Word := Rose.Arch.User_CS;
      Data_Segment    : Word := Rose.Arch.User_DS;
      Privilege_Level : Word := 3)
      return Stack_Frame;
   --  The frame of a process that starts at Start_IP, with its stack at
   --  Start_SP.

   --  What the shared kernel code reads and changes in a frame, without
   --  naming the architecture's registers (ADR 0069, #187).

   function Instruction_Pointer (Frame : Stack_Frame) return Word
   is (Word (Frame.EIP));

   function Stack_Pointer (Frame : Stack_Frame) return Word
   is (Word (Frame.ESP));

   function Invocation_Address
     (Frame : Stack_Frame)
      return Rose.Addresses.Virtual_Address
   is (Rose.Addresses.Virtual_Address (Frame.EAX));
   --  The address of the invocation record of the process's latest system
   --  call: the system call page puts it in EAX.

   procedure Restart_System_Call (Frame : in out Stack_Frame);
   --  Make the process enter the system call page again from its start,
   --  as if its last call hadn't been made yet.

   procedure Put_Registers (Frame : Stack_Frame);
   --  Put every register in Frame on the console.

end Rose.Kernel.Arch;
