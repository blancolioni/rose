--  The interrupt descriptor table on x86_64: 256 gates of 16 bytes, at
--  global_idrt_table, and its pointer, global_irq_pointer, with the
--  table's 64-bit address. The double fault gate switches to the stack
--  in the TSS's IST 1 (Rose.Arch.GDT), so that a double fault caused by a
--  bad kernel stack still has a stack to run on.

private package Rose.Arch.Interrupt_Table.Descriptors is

   procedure Initialize_Table;
   --  Set the table's limit and address in global_irq_pointer.

   procedure Set_Handler
     (Vector  : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler : Exception_Handler);
   --  An interrupt gate for Vector, into the kernel's code segment.

end Rose.Arch.Interrupt_Table.Descriptors;
