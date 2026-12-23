package Block_Probe.Server is

   procedure Create_Server;
   --  Open the console, and register with usb-storage's Block_Devices.
   --  The sticks it tells of are tested once the server is started.

   procedure Start_Server;
   --  Serve, and never return.

end Block_Probe.Server;
