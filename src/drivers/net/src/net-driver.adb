with Rose.System_Calls;

with Net.Server;

procedure Net.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Net.Server.Create_Endpoint_Cap,
      Rescind_Cap     => Net.Server.Rescind_Cap,
      Create_Signal   => Net.Server.Create_Signal_Cap);
   Net.Server.Create_Server;
   Net.Server.Start_Server;
end Net.Driver;
