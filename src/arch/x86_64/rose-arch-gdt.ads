--  The global descriptor table on x86_64 (ADR 0069), in the order that
--  syscall and sysret need (#186):
--
--     8  kernel code (Kernel_CS), long mode
--    16  kernel data (Kernel_DS)
--    24  user data (User_DS)
--    32  user code (User_CS), long mode
--    40  the TSS, a 16-byte descriptor
--
--  The 64-bit TSS holds RSP0, the kernel stack for an entry from user
--  mode, at offset 4 as the i686 TSS holds ESP0, and IST 1, the stack the
--  double fault gate switches to.

package Rose.Arch.GDT is

   procedure Create_GDT;
   pragma Export (C, Create_GDT, "create_gdt");
   --  Fill in the table, the TSS and global_gdt_pointer, with the table's
   --  limit and 64-bit address. The caller loads them (lgdt, ltr).

   TSS_Selector : constant := 40;

end Rose.Arch.GDT;
