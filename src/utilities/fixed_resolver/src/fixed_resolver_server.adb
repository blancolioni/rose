with Rose.Server;

with Rose.Interfaces.Network.Host.Client;
with Rose.Interfaces.Network.Resolver.Server;

package body Fixed_Resolver_Server is

   package Resolver_Server renames Rose.Interfaces.Network.Resolver.Server;

   Context : aliased Rose.Server.Server_Context;

   Host_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  Fixture_Address's Host, which every Resolve gives.

   type Resolver_Object is
     new Resolver_Server.Resolver_Interface with null record;

   overriding function Resolver_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability;

   overriding function Resolve
     (Item : in out Resolver_Object;
      Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  Fixture_Address's host, whatever Name is.

   The_Resolver : aliased Resolver_Object;

   -------------------
   -- Create_Server --
   -------------------

   function Create_Server
     (Hosts : in out
        Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class)
      return Rose.Capabilities.Capability
   is
   begin
      declare
         Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Hosts.Get_Host (Fixture_Address);
      begin
         Host_Cap := Host.Host_Cap;
      end;

      Resolver_Server.Attach (Context, The_Resolver'Access);
      return Resolver_Server.Cap_Of (Context, The_Resolver);
   end Create_Server;

   -------------
   -- Resolve --
   -------------

   overriding function Resolve
     (Item : in out Resolver_Object;
      Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      pragma Unreferenced (Item, Name);
   begin
      return Rose.Interfaces.Network.Host.Client.From_Cap (Host_Cap);
   end Resolve;

   ------------------
   -- Resolver_Cap --
   ------------------

   overriding function Resolver_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability
   is (Resolver_Server.Cap_Of (Context, Item));

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Fixed_Resolver_Server;
