with Rose.System_Calls;

with USB_Storage.Server;

procedure USB_Storage.Driver is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Endpoint => Create_Endpoint_Cap,
      Rescind_Cap     => Rescind_Cap,
      Create_Signal   => Create_Signal_Cap);
   USB_Storage.Server.Create_Server;
   USB_Storage.Server.Start_Server;
end USB_Storage.Driver;
