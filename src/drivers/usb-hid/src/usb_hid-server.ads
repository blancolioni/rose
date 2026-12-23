with Rose.Capabilities;

package USB_HID.Server is

   procedure Create_Server (Sources : Rose.Capabilities.Capability);
   --  Open the console and input's Input_Sources, which is Sources, and
   --  attach the Restorable object. The handlers are registered with usb
   --  once the launch call has completed, when the server is started.

   procedure Start_Server;
   --  Serve, and never return.

end USB_HID.Server;
