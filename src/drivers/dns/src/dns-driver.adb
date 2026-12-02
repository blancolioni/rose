with Rose.System_Calls;

with DNS.Server;

procedure DNS.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => DNS.Server.Create_Endpoint_Cap,
      Create_Signal   => DNS.Server.Create_Signal_Cap);
   DNS.Server.Create_Server;
   DNS.Server.Start_Server;
end DNS.Driver;
