package Rose.Arch.Layout is

   --  Where the kernel is on i686 (Rose.Kernel). The kernel's image,
   --  and the memory that boot.s maps for the heap, start at the same
   --  address.

   Kernel_Virtual_Base : constant := 16#F000_0000#;
   Kernel_Image_Base   : constant := 16#F000_0000#;

end Rose.Arch.Layout;
