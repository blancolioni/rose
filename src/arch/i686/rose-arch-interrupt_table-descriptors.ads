--  The interrupt descriptor table on i686: 256 gates of 8 bytes, at
--  global_idrt_table. boot.s puts the table's address in
--  global_irq_pointer and loads it.

private package Rose.Arch.Interrupt_Table.Descriptors is

   procedure Initialize_Table;
   --  Set the table's limit in global_irq_pointer.

   procedure Set_Handler
     (Vector  : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler : Exception_Handler);
   --  An interrupt gate for Vector, into the kernel's code segment.

end Rose.Arch.Interrupt_Table.Descriptors;
