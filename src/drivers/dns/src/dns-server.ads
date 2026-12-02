with Rose.Capabilities;

package DNS.Server is

   --  The resolver's process (ADR 0007, section 4, #300). It publishes
   --  Network.Resolver, and looks names up with the name servers that
   --  net's Status gives, over a datagram endpoint for each, which it
   --  opens on its own Remote_Hosts. It gives the Host for an address
   --  from that Remote_Hosts too, so it can only return hosts in its set.
   --
   --  A Resolve that has to wait for an answer is held (#1072), so that
   --  dns goes on serving others. Answers come by a signal, which each
   --  endpoint is Notified with, and retries by a signal from the timer.

   --  The caps of dns.driver, in its order, and then the two that the
   --  installer gives it (requires_network).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Timer_Cap           : constant Rose.Capabilities.Capability := 4;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 5;
   Hosts_Cap           : constant Rose.Capabilities.Capability := 6;
   Status_Cap          : constant Rose.Capabilities.Capability := 7;

   procedure Create_Server;
   --  Open the network's caps and the timer, and publish
   --  Network.Resolver.

   procedure Start_Server;

end DNS.Server;
