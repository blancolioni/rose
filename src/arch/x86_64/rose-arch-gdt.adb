with Ada.Unchecked_Conversion;
with System;

package body Rose.Arch.GDT is

   function To_Word_64 is
     new Ada.Unchecked_Conversion (System.Address, Word_64);

   type GDT_Pointer_Record is
      record
         Limit : Word_16;
         Base  : Word_64;
      end record
     with Pack, Size => 80;

   Global_GDT_Pointer : GDT_Pointer_Record;
   pragma Export (C, Global_GDT_Pointer, "global_gdt_pointer");

   type GDT_Entry is array (0 .. 7) of Word_8
     with Pack, Size => 64;

   type GDT_Entry_Table is array (Word_8) of GDT_Entry
     with Pack, Size => 64 * 256;

   GDTs : GDT_Entry_Table;
   pragma Export (C, GDTs, "global_gdt");

   Stack_Bytes : constant := 4096;

   Interrupt_Stack : array (1 .. Stack_Bytes) of Word_8
     with Alignment => 16;
   pragma Export (C, Interrupt_Stack, "interrupt_stack");
   --  The stack in RSP0: an exception or interrupt from user mode arrives
   --  on it, and the entry code copies its frame to the process (#186).

   Double_Fault_Stack : array (1 .. Stack_Bytes) of Word_8
     with Alignment => 16;

   type Task_State_Segment is
     array (0 .. 25) of Word_32;
   --  104 bytes. Words 1 and 2 are RSP0 (offset 4), 9 and 10 are IST 1
   --  (offset 36), and the high half of word 25 is the I/O map base
   --  (offset 102).

   pragma Compile_Time_Error
     (Task_State_Segment'Size /= 104 * 8,
      "the 64-bit TSS is 104 bytes");

   Global_TSS : Task_State_Segment :=
                  (others => 0);
   pragma Export (C, Global_TSS, "global_tss");

   RSP0_Word : constant := 1;
   IST1_Word : constant := 9;

   procedure Set_Segment
     (Entry_Index : Word_8;
      Access_Byte : Word_8;
      Code        : Boolean);
   --  A flat segment: base 0, limit 4 GB in pages. Code segments are long
   --  mode (L set, D clear); data segments ignore both.

   procedure Set_TSS_Descriptor (Entry_Index : Word_8);
   --  The 16-byte descriptor of Global_TSS, in Entry_Index and the entry
   --  after it.

   procedure Set_TSS_Stack
     (First_Word : Natural;
      Stack      : System.Address);

   ----------------
   -- Create_GDT --
   ----------------

   procedure Create_GDT is
   begin
      Global_GDT_Pointer :=
        (Limit => GDTs'Size / 8 - 1,
         Base  => To_Word_64 (GDTs'Address));
      GDTs := (others => (others => 0));

      Set_Segment (Kernel_CS / 8, 16#9A#, Code => True);
      Set_Segment (Kernel_DS / 8, 16#92#, Code => False);
      Set_Segment (User_DS / 8, 16#F2#, Code => False);
      Set_Segment (User_CS / 8, 16#FA#, Code => True);

      Set_TSS_Stack (RSP0_Word, Interrupt_Stack'Address);
      Set_TSS_Stack (IST1_Word, Double_Fault_Stack'Address);

      --  No I/O permission map: its base is past the end of the TSS.
      Global_TSS (25) := 104 * 65536;

      Set_TSS_Descriptor (TSS_Selector / 8);
   end Create_GDT;

   -----------------
   -- Set_Segment --
   -----------------

   procedure Set_Segment
     (Entry_Index : Word_8;
      Access_Byte : Word_8;
      Code        : Boolean)
   is
      Target : GDT_Entry renames GDTs (Entry_Index);
   begin
      Target := (0 => 16#FF#, 1 => 16#FF#,
                 2 | 3 | 4 | 7 => 0,
                 5 => Access_Byte,
                 6 => (if Code then 16#AF# else 16#CF#));
   end Set_Segment;

   ------------------------
   -- Set_TSS_Descriptor --
   ------------------------

   procedure Set_TSS_Descriptor (Entry_Index : Word_8) is
      Base  : constant Word_64 := To_Word_64 (Global_TSS'Address);
      Limit : constant Word_64 := Task_State_Segment'Size / 8 - 1;
      Low   : GDT_Entry renames GDTs (Entry_Index);
      High  : GDT_Entry renames GDTs (Entry_Index + 1);
   begin
      Low :=
        (0 => Word_8 (Limit mod 256),
         1 => Word_8 (Limit / 256 mod 256),
         2 => Word_8 (Base mod 256),
         3 => Word_8 (Base / 2 ** 8 mod 256),
         4 => Word_8 (Base / 2 ** 16 mod 256),
         5 => 16#89#,
         6 => Word_8 (Limit / 2 ** 16 mod 16),
         7 => Word_8 (Base / 2 ** 24 mod 256));
      High :=
        (0 => Word_8 (Base / 2 ** 32 mod 256),
         1 => Word_8 (Base / 2 ** 40 mod 256),
         2 => Word_8 (Base / 2 ** 48 mod 256),
         3 => Word_8 (Base / 2 ** 56 mod 256),
         4 .. 7 => 0);
   end Set_TSS_Descriptor;

   -------------------
   -- Set_TSS_Stack --
   -------------------

   procedure Set_TSS_Stack
     (First_Word : Natural;
      Stack      : System.Address)
   is
      Value : constant Word_64 := To_Word_64 (Stack) + Stack_Bytes;
   begin
      Global_TSS (First_Word) := Word_32 (Value mod 2 ** 32);
      Global_TSS (First_Word + 1) := Word_32 (Value / 2 ** 32);
   end Set_TSS_Stack;

end Rose.Arch.GDT;
