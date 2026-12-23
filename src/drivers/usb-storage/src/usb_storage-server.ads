package USB_Storage.Server is

   procedure Create_Server;
   --  Open the console, attach the Restorable object and publish
   --  Block_Devices. The handler is registered with usb when the server
   --  is started, once the install has the published interface.

   procedure Start_Server;
   --  Serve, and never return.

end USB_Storage.Server;
