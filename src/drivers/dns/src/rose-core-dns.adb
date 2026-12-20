with DNS_Server;

procedure Rose.Core.DNS
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Resolver        : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Resolver and Replaceable caps,
   --  and then the generated main runs DNS_Server.Start_Server, which
   --  never returns.

   DNS_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Resolver        => Resolver,
      Control         => Control);
end Rose.Core.DNS;
