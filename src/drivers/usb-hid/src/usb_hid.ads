with Rose.Capabilities;

package USB_HID is

   --  usb-hid reads the USB keyboards and mice that speak the boot
   --  protocol (ADR 0070, sections 1 and 7, #1779). It takes them from
   --  usb, reads their reports through the controller process's
   --  USB_Device caps, and adds a source to input for each: it pushes
   --  keys and movement to the source, and never waits on input calling
   --  it back, since input never calls a source.

   pragma Pure (USB_HID);

   --  The caps of usb-hid.driver, after the command's own two (1 is its
   --  Process, 2 its endpoint), then the console and usb's registry,
   --  which the installer gives after them (requires_usb).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 6;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 7;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 8;
   USB_Registry_Cap    : constant Rose.Capabilities.Capability := 9;

end USB_HID;
