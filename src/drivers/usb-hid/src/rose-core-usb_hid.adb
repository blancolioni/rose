with USB_HID_Server;

procedure Rose.Core.USB_HID
  (Input_Sources_Service : in out
     Rose.Interfaces.Devices.Input_Sources.Input_Sources_Object'Class)
is
begin
   --  The launch call completes, with no results, and then the generated
   --  main runs USB_HID_Server.Start_Server, which never returns.

   USB_HID_Server.Create_Server
     (Input_Sources_Service.Input_Sources_Cap);
end Rose.Core.USB_HID;
