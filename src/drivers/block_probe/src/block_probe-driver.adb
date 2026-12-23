with Rose.System_Calls;

with Block_Probe.Server;

procedure Block_Probe.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Create_Endpoint_Cap,
      Create_Signal   => Create_Signal_Cap);
   Block_Probe.Server.Create_Server;
   Block_Probe.Server.Start_Server;
end Block_Probe.Driver;
