package USB_Probe.Server is

   procedure Create_Server;
   --  Open the console, and register the handler with usb for the three
   --  kinds of interface. usb offers them once the server is started.

   procedure Start_Server;
   --  Serve, and never return.

end USB_Probe.Server;
