--  The install media's RAM disk (#1773). When GRUB has loaded the install
--  media's image into memory, for an install from a USB stick, this boot
--  module serves it as a read-only Storage.Block_Array of 2048-byte
--  blocks, which init gives isofs in place of ata's hd1. Without an
--  image, it serves an empty array.

with Rose.Capabilities;

package Ramdisk is

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 1;
   Get_Cap_From_Set    : constant Rose.Capabilities.Capability := 2;

   Console_Cap         : Rose.Capabilities.Capability;
   Image_Cap           : Rose.Capabilities.Capability;
   --  The kernel's Map_Image_Range cap for the image, from init's
   --  Install_Image_Cap, or null if there is no image.

end Ramdisk;
