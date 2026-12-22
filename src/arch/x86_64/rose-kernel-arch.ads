with Rose.Addresses;
with Rose.Arch;
with Rose.Words;                       use Rose.Words;

package Rose.Kernel.Arch is

   --  A process's registers, as the entry code in mp.s saves them (#186):
   --  the general registers in their encoding order, RAX lowest, below
   --  the frame that the processor pushes on an interrupt (RIP, CS,
   --  RFLAGS, RSP and SS). The layout is fixed by the representation
   --  clause, because mp.s depends on it and a checkpoint saves it
   --  (ADR 0069, decision 6).

   type Stack_Frame is
      record
         RAX    : Word;
         RCX    : Word;
         RDX    : Word;
         RBX    : Word;
         RBP    : Word;
         RSI    : Word;
         RDI    : Word;
         R8     : Word;
         R9     : Word;
         R10    : Word;
         R11    : Word;
         R12    : Word;
         R13    : Word;
         R14    : Word;
         R15    : Word;
         RIP    : Word;
         CS     : Word;
         RFLAGS : Word;
         RSP    : Word;
         SS     : Word;
      end record;

   for Stack_Frame use
      record
         RAX    at 0 range 0 .. 63;
         RCX    at 8 range 0 .. 63;
         RDX    at 16 range 0 .. 63;
         RBX    at 24 range 0 .. 63;
         RBP    at 32 range 0 .. 63;
         RSI    at 40 range 0 .. 63;
         RDI    at 48 range 0 .. 63;
         R8     at 56 range 0 .. 63;
         R9     at 64 range 0 .. 63;
         R10    at 72 range 0 .. 63;
         R11    at 80 range 0 .. 63;
         R12    at 88 range 0 .. 63;
         R13    at 96 range 0 .. 63;
         R14    at 104 range 0 .. 63;
         R15    at 112 range 0 .. 63;
         RIP    at 120 range 0 .. 63;
         CS     at 128 range 0 .. 63;
         RFLAGS at 136 range 0 .. 63;
         RSP    at 144 range 0 .. 63;
         SS     at 152 range 0 .. 63;
      end record;

   for Stack_Frame'Size use 160 * 8;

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
   is (Frame.RIP);

   function Stack_Pointer (Frame : Stack_Frame) return Word
   is (Frame.RSP);

   function Invocation_Address
     (Frame : Stack_Frame)
      return Rose.Addresses.Virtual_Address
   is (Rose.Addresses.Virtual_Address (Frame.RDI));
   --  The address of the invocation record of the process's latest system
   --  call. Enter_Kernel's argument arrives in RDI, and the system call
   --  page leaves it there (#186).

   procedure Restart_System_Call (Frame : in out Stack_Frame);
   --  Make the process enter the system call page again from its start,
   --  as if its last call hadn't been made yet.

   procedure Put_Registers (Frame : Stack_Frame);
   --  Put every register in Frame on the console.

end Rose.Kernel.Arch;
