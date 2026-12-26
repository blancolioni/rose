with NTP_Server;
with Rose.Random_Service;

procedure Rose.Core.NTP
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Random_Service  : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The generated main opens the random role from the launch call, but
   --  a new version that takes over has it from the old one (#901), so
   --  open it here too: Rose.Random reads it for the requests' nonces.

   Rose.Random_Service.Open (Random_Service.Random_Cap);

   --  The launch call completes with the Replaceable cap, and then the
   --  generated main runs NTP_Server.Start_Server, which never returns.

   NTP_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Control         => Control);
end Rose.Core.NTP;
