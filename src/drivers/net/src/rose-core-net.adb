with Net_Server;

procedure Rose.Core.Net
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Stack           : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Network.Stack and Replaceable
   --  caps, and then the generated main runs Net_Server.Start_Server,
   --  which never returns.

   Net_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Stack           => Stack,
      Control         => Control);
end Rose.Core.Net;
