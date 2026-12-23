package USB.Server is

   --  usb's server: Devices.USB_Registry, published, a Devices.USB_Offers
   --  for each handler, and Restorable.
   --
   --  usb never calls a class process: it invokes a handler's signal,
   --  and the class process takes its offers itself. It calls the
   --  controllers only to take their changes, when they signal it, never
   --  while it serves a call: Add_Controller signals usb itself, and the
   --  changes are taken when that signal comes, once the call has
   --  returned. So no process that calls usb is ever waiting for usb
   --  while usb waits for it.

   procedure Create_Server;
   --  Open the console, make the signals, and publish the registry

   procedure Start_Server;
   --  Serve, and never return

end USB.Server;
