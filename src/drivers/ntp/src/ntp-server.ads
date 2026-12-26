with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package NTP.Server is

   --  The NTP client's process (ADR 0072, sections 2 and 6). It serves
   --  nothing but its restore notice and its Replaceable interface: it
   --  asks the network's time servers, and the defaults, in rounds that
   --  NTP.Polling schedules, and corrects the clock through Clock_Sync
   --  when they agree.
   --
   --  It never waits in net: each round's endpoints are Notified with a
   --  signal, and the end of a round, and the next, come by a signal from
   --  the timer. It does wait in dns, to resolve a server's name.
   --
   --  It is the command Rose.Core.NTP, and a new version of the program
   --  can take over from a running one (ADR 0032, #1094), with its
   --  schedule.

   --  The caps of ntp.driver, in its order, after the command's own two
   --  (1 is its Process, 2 its endpoint), and then the four that the
   --  install gives it (#1884): net's Remote_Hosts and Status, dns's
   --  Resolver, and the clock's Clock_Sync. An update keeps them in these
   --  slots.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;
   Hosts_Cap           : constant Rose.Capabilities.Capability := 6;
   Status_Cap          : constant Rose.Capabilities.Capability := 7;
   Resolver_Cap        : constant Rose.Capabilities.Capability := 8;
   Clock_Sync_Cap      : constant Rose.Capabilities.Capability := 9;

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The client's state, for a new version: its schedule and servers.
   --  The endpoints of a round in progress are released, and that round
   --  takes no more replies.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Open the install caps and the timer, attach the restore notice,
   --  and set a timer, at whose signal the first round starts, or a new
   --  version carries on with the schedule it took over. Return the
   --  Replaceable cap, Control. Cap_Set_Service is the cap set server's
   --  Constructor, for the handover.

   procedure Start_Server;
   --  Serve, and never return.

end NTP.Server;
