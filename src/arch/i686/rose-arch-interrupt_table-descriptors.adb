with Ada.Unchecked_Conversion;

with Rose.Words;                       use Rose.Words;

package body Rose.Arch.Interrupt_Table.Descriptors is

   type IDRT_Record is
      record
         Limit : Word_16;
         Base  : Word_32;
      end record
     with Pack, Size => 48;

   Global_Irq_Pointer : IDRT_Record;
   pragma Export (C, Global_Irq_Pointer, "global_irq_pointer");

   type IDRT_Entry is new Word_64;

   type IDRT_Entry_Table is array (Word_8) of IDRT_Entry
     with Pack, Size => 64 * 256;

   IDRT_Table : IDRT_Entry_Table;
   pragma Export (C, IDRT_Table, "global_idrt_table");

   ----------------------
   -- Initialize_Table --
   ----------------------

   procedure Initialize_Table is
   begin
      Global_Irq_Pointer.Limit := IDRT_Table'Size / 8 - 1;
   end Initialize_Table;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Vector  : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler : Exception_Handler)
   is
      function To_Word_32 is
        new Ada.Unchecked_Conversion (Exception_Handler, Word_32);
      H         : constant Word_32 := To_Word_32 (Handler);
      Selector  : constant Word_16 := Kernel_CS;
      Type_Attr : constant Word_8 := 16#8E#;
   begin
      IDRT_Table (Word_8 (Vector)) :=
        IDRT_Entry (H / 2 ** 16) * 2 ** 48
        + IDRT_Entry (Type_Attr) * 2 ** 40
        + IDRT_Entry (Selector) * 2 ** 16
        + IDRT_Entry (H mod 2 ** 16) * 2 ** 0;
   end Set_Handler;

end Rose.Arch.Interrupt_Table.Descriptors;
