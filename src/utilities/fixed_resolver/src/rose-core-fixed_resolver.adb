with Fixed_Resolver_Server;

procedure Rose.Core.Fixed_Resolver
  (Remote_Hosts_Service : in out
     Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   Resolver             : out Rose.Capabilities.Capability)
is
begin
   --  The generated main serves Resolver once the launch call completes.

   Resolver := Fixed_Resolver_Server.Create_Server (Remote_Hosts_Service);
end Rose.Core.Fixed_Resolver;
