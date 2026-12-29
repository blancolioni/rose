with Serial_Input_Server;

procedure Rose.Core.Serial_Input
  (Input_Sources_Service : in out
     Rose.Interfaces.Devices.Input_Sources.Input_Sources_Object'Class)
is
begin
   --  The launch call completes, with no results, and then the generated
   --  main runs Serial_Input_Server.Start_Server, which never returns.

   Serial_Input_Server.Create_Server
     (Input_Sources_Service.Input_Sources_Cap);
end Rose.Core.Serial_Input;
