--  Support for Kernel modules
with System.Storage_Elements;

with Rose.Words;

package Rose.Kernel.Modules is

   Max_Kernel_Modules : constant := 32;

   type Module_Index is range 1 .. Max_Kernel_Modules;

   Init_Module              : constant Module_Index := 1;

   function Last_Boot_Module return Module_Index;

   procedure Relocate is null;
   --  Move modules to safe memory

   procedure Add_Module
     (Name        : String;
      Base, Bound : Physical_Address);

   procedure Get_Module_Image
     (Module : Module_Index;
      Base   : out System.Address;
      Length : out System.Storage_Elements.Storage_Count);

   procedure Get_Module_Name
     (Module  : Module_Index;
      Name    : out String;
      Last    : out Natural);

   Install_Image_Name : constant String := "install-image";
   --  A boot module with this name is the install media's image, which
   --  GRUB loads from the device it booted from, for an install from a
   --  USB stick (#1773). It isn't one of the boot modules: it can lie
   --  above the boot mapping, it isn't in the fixed lists that
   --  Rose.Kernel.Modules.Init checks, and the kernel never reads it. Its
   --  pages are kept from the memory server, and init's Install_Image_Cap
   --  maps them, read-only, for the ramdisk boot module.

   Kernel_Heap_Name : constant String := "kernel-heap";
   --  A boot module with this name only makes room for the kernel's heap,
   --  which has to be below the boot mapping. GRUB puts each module at
   --  the lowest address that it fits, so the install image, which is
   --  bigger than the boot mapping, would fill the memory after the boot
   --  modules, and leave none below it. The install media's "from
   --  memory" entry has GRUB load this module before the image. It isn't
   --  one of the boot modules either, and its pages are left free, for
   --  the heap and then the memory server. Its contents are never read.

   procedure Set_Install_Image
     (Base, Bound : Physical_Address);
   --  Record the install image's pages, from Base, which is page-aligned,
   --  to Bound, which is rounded up to a page.

   function Install_Image_First_Page return Physical_Page_Address;

   function Install_Image_Pages return Rose.Words.Word;
   --  The number of pages in the install image, or 0 if there is none.

end Rose.Kernel.Modules;
