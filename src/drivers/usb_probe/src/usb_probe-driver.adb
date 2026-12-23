with Rose.System_Calls;

with USB_Probe.Server;

procedure USB_Probe.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Create_Endpoint_Cap,
      Create_Signal   => Create_Signal_Cap);
   USB_Probe.Server.Create_Server;
   USB_Probe.Server.Start_Server;
end USB_Probe.Driver;
