--  Bus-master DMA on the PCI IDE controller's primary channel (#1233).
--  The controller moves a command's sectors between the drive and a
--  buffer in DMA pages, which the server copies to or from the client's
--  buffer.  Without init's caps for it, or if the controller can't be a
--  bus master, the server keeps to PIO.

with System.Storage_Elements;

with Rose.Interfaces.Devices.Pci_Device.Client;

package ATA.DMA is

   Max_Bytes : constant := 65536;
   --  The most bytes for one command: the buffer, which one PRD entry
   --  describes, since the buffer doesn't cross a 64 KiB boundary.

   procedure Initialize
     (Device : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client);
   --  Map the DMA pages and make the controller a bus master, if init
   --  gave the caps.

   function Available return Boolean;

   procedure Prepare
     (Write : Boolean;
      Bytes : System.Storage_Elements.Storage_Count);
   --  Set up a transfer of Bytes, before the drive is sent the command.

   procedure Start;
   --  Start the controller, after the drive has the command.

   function Finish return Boolean;
   --  Stop the controller after the drive's interrupt, and return True
   --  if it moved everything without an error.

   procedure Stop;
   --  Stop the controller, after a failed command.

   procedure Copy_To_Buffer
     (From  : System.Address;
      Bytes : System.Storage_Elements.Storage_Count);

   procedure Copy_From_Buffer
     (To    : System.Address;
      Bytes : System.Storage_Elements.Storage_Count);

end ATA.DMA;
