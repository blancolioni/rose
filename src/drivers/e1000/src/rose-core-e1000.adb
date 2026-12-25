with E1000_Server;

procedure Rose.Core.E1000
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Source_Service  : in out
     Rose.Interfaces.Entropy.Source.Source_Object'Class;
   Device          : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Network_Device and Replaceable
   --  caps, and then the generated main runs
   --  E1000_Server.Start_Server, which never returns.

   E1000_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Source_Service  => Source_Service.Source_Cap,
      Device          => Device,
      Control         => Control);
end Rose.Core.E1000;
