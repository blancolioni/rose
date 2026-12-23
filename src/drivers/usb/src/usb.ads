with Rose.Capabilities;

package USB is

   --  usb matches the interfaces of USB devices to the class processes
   --  that take them (ADR 0070, sections 1 and 3, #2012). Controller
   --  processes give it their changes, class processes register
   --  handlers, and usb offers each interface to the handlers that match
   --  it. It holds nothing but the caps it is given, and is not on the
   --  path of the transfers, which go from a class process straight to
   --  the controller process.

   pragma Pure (USB);

   --  The caps of usb.driver, after its Process (1), and then the
   --  console, which the installer gives it (requires_console).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 4;

end USB;
