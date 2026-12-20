with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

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
   --
   --  It is the command Rose.Core.DNS, and a new version of the program
   --  can take over from a running one (ADR 0032, #1094), with its
   --  name servers' endpoints.

   --  The caps of dns.driver, in its order, after the command's own two
   --  (1 is its Process, 2 its endpoint), and then the two that the
   --  installer gives it (requires_network).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 6;
   Hosts_Cap           : constant Rose.Capabilities.Capability := 7;
   Status_Cap          : constant Rose.Capabilities.Capability := 8;

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The resolver's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Resolver        : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Open the network's caps and the timer, and attach the resolver.
   --  A fresh dns publishes Network.Resolver. One that took over attaches
   --  it with the identifiers that clients' caps name, gives the resolver
   --  the name servers whose endpoints it took over, and sets a timer, at
   --  whose signal the Resolve calls that moved to it look their names
   --  up again. Return the Resolver cap, and the Replaceable cap,
   --  Control. Cap_Set_Service is the cap set server's Constructor, for
   --  the handover.

   procedure Start_Server;
   --  Serve, and never return.

end DNS.Server;
