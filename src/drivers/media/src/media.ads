with Rose.Capabilities;

package Media is

   --  media serves the FAT file systems on the USB sticks, read-only, as
   --  //media (ADR 0078, #2035). It takes each stick's block array from
   --  usb-storage's Storage.Block_Devices, reads it with Fat_Trees, and
   --  serves each file system's tree with Read_Only_Trees.Services. It
   --  calls only usb-storage, for blocks, and zones, for the system's
   --  zone, in which it reads a stick's times (ADR 0079, section 7;
   --  #2160), and never a client.

   pragma Pure (Media);

   --  The caps of media.driver, after the command's own two (1 is its
   --  Process, 2 its endpoint), then the console and usb-storage's
   --  Block_Devices, which the installer gives after them
   --  (requires_block_devices).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 5;
   Block_Devices_Cap   : constant Rose.Capabilities.Capability := 6;

end Media;
