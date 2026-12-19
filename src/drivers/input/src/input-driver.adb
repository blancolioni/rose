with Rose.System_Calls;

with Input.Server;

procedure Input.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Create_Endpoint_Cap);
   Input.Server.Create_Server;
   Input.Server.Start_Server;
end Input.Driver;
