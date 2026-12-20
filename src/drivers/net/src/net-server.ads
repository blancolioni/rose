with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Net.Server is

   --  The network server's process (ADR 0007, #296). It keeps one
   --  Net.Links.Link on the card's Devices.Network_Device, with a
   --  Net.Pings.Pinger for ICMP and Net.Datagrams for UDP, and publishes
   --  Network.Stack (#297): the whole network, as Full_Access, and its
   --  Configuration. It serves a Host for each address that it is asked
   --  for, whose Echo it holds until the reply comes, a Service for each
   --  port on a host, a Datagram for each endpoint opened on a Service
   --  (#298), a Connection for each TCP connection (#301), opened on a
   --  Service or accepted by a Listener on a Local_Port, and Remote_Hosts
   --  restricted to a network.
   --
   --  Frames arrive by a signal from the card's process, and deadlines by
   --  a signal from the timer (ADR 0007, section 2): net calls only the
   --  card and the timer, which answer at once.

   --  net is the command Rose.Core.Net, which the install launches
   --  (#1262). Its caps are install caps: a command's first two are its
   --  Process and its endpoint, then come the caps of net.driver, in its
   --  order, and then the two that the installer gives it
   --  (requires_network_device). An update keeps them, so a new version
   --  uses the same slots (#1094).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Rescind_Cap         : constant Rose.Capabilities.Capability := 4;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 5;
   Timer_Cap           : constant Rose.Capabilities.Capability := 6;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 7;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 8;
   Card_Cap            : constant Rose.Capabilities.Capability := 9;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 10;

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  net's state, for a new version (ADR 0032, ADR 0007 section 8):
   --  the identifiers of its objects, with what each one names; its
   --  address, its name servers and its DHCP client; the endpoints that
   --  are open, with their ports and their holders' signals; the
   --  listeners; and the connections that it has given out.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  Read the old version's state, which Create_Server then takes over.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Stack           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Open the console, the timer and the card, ask the card for its
   --  signal, and start DHCP (#299). With no card (a MAC address of 0),
   --  net serves its configuration and loopback, and nothing else. On a
   --  test install, once DHCP has given it an address, it asks for the
   --  gateway's. Stack is the Network.Stack, and Control the
   --  Replaceable.
   --
   --  A version that takes over from an old one (Read_State) attaches
   --  its objects with the old identifiers, and carries on with its
   --  address, its lease, its endpoints and its listeners, as after a
   --  restore: the neighbours, the echoes and the datagrams that were
   --  queued are gone, and the connections are reset, so their held
   --  calls fail. The held Echo and Connect calls start again.

   procedure Start_Server;

end Net.Server;
