with Rose.Capabilities;

package USB_Probe is

   --  usb_probe is the class process of the USB tests (#1778). It
   --  registers with usb for the bulk-only SCSI stick (class 8 subclass
   --  6 protocol 80), takes each that usb offers, and writes on the
   --  console what it reads through the interface's cap: the device
   --  descriptor and the stick's INQUIRY. When usb says that the stick
   --  has gone, it checks that a call through the old cap fails. The
   --  keyboard and the mouse are usb-hid's (#1779). Only a test install
   --  has it.

   pragma Pure (USB_Probe);

   --  The caps of usb_probe.driver, after its Process (1), and then the
   --  console and usb's registry, which the installer gives it
   --  (requires_usb, #2012).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 4;
   USB_Registry_Cap    : constant Rose.Capabilities.Capability := 5;

end USB_Probe;
