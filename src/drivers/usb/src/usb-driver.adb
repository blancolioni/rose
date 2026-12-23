with Rose.System_Calls;

with USB.Server;

procedure USB.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Create_Endpoint_Cap,
      Create_Signal   => Create_Signal_Cap);
   USB.Server.Create_Server;
   USB.Server.Start_Server;
end USB.Driver;
