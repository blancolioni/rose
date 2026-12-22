package Rose.Arch.Layout is

   --  Where the kernel is on x86_64 (Rose.Kernel, ADR 0069, decision 2).
   --  The image is linked in the top 2 GB, for -mcmodel=kernel. The
   --  memory that boot.s maps for the heap has its own part of the
   --  higher half, apart from the map of all of physical memory that
   --  the page table uses (#187).

   Kernel_Virtual_Base : constant := 16#FFFF_C000_0000_0000#;
   Kernel_Image_Base   : constant := 16#FFFF_FFFF_8000_0000#;

   Physical_Map_Base   : constant := 16#FFFF_8000_0000_0000#;
   --  boot.s maps all of physical memory here, which is at most 4 GB.
   --  The page table reaches every table and frame through it.

end Rose.Arch.Layout;
