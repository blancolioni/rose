with Rose.Capabilities;

package Net.Server is

   --  The network server's process (ADR 0007, #296). It keeps one
   --  Net.Links.Link on the card's Devices.Network_Device, with a
   --  Net.Pings.Pinger for ICMP, and publishes Network.Stack (#297): the
   --  whole network, as Full_Access, and its Configuration. It serves a
   --  Host for each address that it is asked for, whose Echo it holds
   --  until the reply comes, and Remote_Hosts restricted to a network.
   --
   --  Frames arrive by a signal from the card's process, and deadlines by
   --  a signal from the timer (ADR 0007, section 2): net calls only the
   --  card and the timer, which answer at once.

   --  The caps of net.driver, in its order, and then the two that the
   --  installer gives it (requires_network_device).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Timer_Cap           : constant Rose.Capabilities.Capability := 4;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 5;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 6;
   Card_Cap            : constant Rose.Capabilities.Capability := 7;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 8;

   procedure Create_Server;
   --  Open the console, the timer and the card, ask the card for its
   --  signal, and publish Network.Configuration. With no card (a MAC
   --  address of 0), net serves its configuration and nothing else. On
   --  a test install, it takes QEMU's address and asks for the gateway's.

   procedure Start_Server;

end Net.Server;
