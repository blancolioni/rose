with Rose.Capabilities;

with Rose.Interfaces.Network.Remote_Hosts;

package Fixed_Resolver_Server is

   --  The resolver of the fixed_resolver command (#1867): a
   --  Network.Resolver that resolves every name to Fixture_Address. It is
   --  here, and not in the command's procedure, because it outlives the
   --  launch call: fixed_resolver completes with it, and then serves it
   --  until its bank is destroyed.

   Fixture_Address : constant String := "10.0.2.100";
   --  The host that QEMU's user-mode network gives the boot tests'
   --  fixtures (scripts/qemu-test-lib.sh).

   function Create_Server
     (Hosts : in out
        Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class)
      return Rose.Capabilities.Capability;
   --  Get Fixture_Address's host from Hosts, make the resolver, and return
   --  its cap, which fixed_resolver completes with. Raises if Hosts
   --  doesn't grant the address.

   procedure Start_Server;
   --  Serve the resolver, until fixed_resolver's bank is destroyed.

end Fixed_Resolver_Server;
