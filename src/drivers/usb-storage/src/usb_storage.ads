with Rose.Capabilities;

package USB_Storage is

   --  usb-storage serves the USB sticks (ADR 0070, sections 1, 4 and 5,
   --  #1780). It takes the bulk-only SCSI interfaces that usb offers it,
   --  speaks SCSI to the first LUN of each through the controller
   --  process's USB_Device cap, and serves each as a
   --  Storage.Removable_Block_Array, which it rescinds when the stick
   --  goes, and after a restore. It tells the processes that registered
   --  with its Storage.Block_Devices of each stick that comes and goes
   --  with a signal, and never calls them.

   pragma Pure (USB_Storage);

   --  The caps of usb-storage.driver, after its Process (1), and then the
   --  console and usb's registry, which the installer gives it
   --  (requires_usb).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Rescind_Cap         : constant Rose.Capabilities.Capability := 4;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 5;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 6;
   USB_Registry_Cap    : constant Rose.Capabilities.Capability := 7;

end USB_Storage;
