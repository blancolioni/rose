with Ada.Unchecked_Conversion;

with System;

with Rose.Words;                       use Rose.Words;

package body Rose.Arch.Interrupt_Table.Descriptors is

   type IDT_Pointer_Record is
      record
         Limit : Word_16;
         Base  : Word_64;
      end record
     with Pack, Size => 80;

   Global_Irq_Pointer : IDT_Pointer_Record;
   pragma Export (C, Global_Irq_Pointer, "global_irq_pointer");

   type IDT_Gate is array (0 .. 1) of Word_64
     with Pack, Size => 128;
   --  Word 0: offset bits 0 .. 15, the selector, the IST, the type and
   --  offset bits 16 .. 31. Word 1: offset bits 32 .. 63.

   type IDT_Gate_Table is array (Word_8) of IDT_Gate
     with Pack, Size => 128 * 256;

   IDT : IDT_Gate_Table
     with Alignment => 16;
   pragma Export (C, IDT, "global_idrt_table");

   Double_Fault_IST : constant := 1;

   ----------------------
   -- Initialize_Table --
   ----------------------

   procedure Initialize_Table is
      function To_Word_64 is
        new Ada.Unchecked_Conversion (System.Address, Word_64);
   begin
      Global_Irq_Pointer :=
        (Limit => IDT'Size / 8 - 1,
         Base  => To_Word_64 (IDT'Address));
   end Initialize_Table;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Vector  : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler : Exception_Handler)
   is
      use type Rose.Arch.Interrupts.Interrupt_Vector;
      function To_Word_64 is
        new Ada.Unchecked_Conversion (Exception_Handler, Word_64);
      H         : constant Word_64 := To_Word_64 (Handler);
      Selector  : constant Word_64 := Kernel_CS;
      Type_Attr : constant Word_64 := 16#8E#;
      IST       : constant Word_64 :=
                    (if Vector = Rose.Arch.Interrupts.Double_Fault
                     then Double_Fault_IST
                     else 0);
   begin
      IDT (Word_8 (Vector)) :=
        (0 => H mod 2 ** 16
                + Selector * 2 ** 16
                + IST * 2 ** 32
                + Type_Attr * 2 ** 40
                + H / 2 ** 16 mod 2 ** 16 * 2 ** 48,
         1 => H / 2 ** 32);
   end Set_Handler;

end Rose.Arch.Interrupt_Table.Descriptors;
