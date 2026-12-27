with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package NTP.Server is

   --  The NTP client's process (ADR 0072, sections 2 and 6). It serves
   --  its restore notice, its Replaceable interface and
   --  Time.Time_Servers_Admin, which sets the servers it asks (#1885). It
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
   --  (1 is its Process, 2 its endpoint). An update keeps them in these
   --  slots. The rest are roles of the launch call that init makes
   --  (#1884), which the handover passes on to a new version (#901).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;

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
      Hosts_Cap       : Rose.Capabilities.Capability;
      Status_Cap      : Rose.Capabilities.Capability;
      Resolver_Cap    : Rose.Capabilities.Capability;
      Clock_Sync_Cap  : Rose.Capabilities.Capability;
      Library_Cap     : Rose.Capabilities.Capability;
      Settings_Cap    : Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Open the roles' caps and the timer, attach the restore notice, and
   --  set a timer, at whose signal the first round starts, or a new
   --  version carries on with the schedule it took over. Return the
   --  Replaceable cap, Control. Cap_Set_Service is the cap set server's
   --  Constructor, for the handover; Hosts_Cap and Status_Cap are net's
   --  Remote_Hosts and Status, Resolver_Cap dns's Resolver, Clock_Sync_Cap
   --  the clock's Clock_Sync, Library_Cap the library's rose-core
   --  directory, read-only, whose ntp-servers file is the default list,
   --  and Settings_Cap its rose-core/settings, writable, whose
   --  ntp-servers file, if there is one, replaces it. Admin is the
   --  Time.Time_Servers_Admin that writes that file.

   procedure Start_Server;
   --  Serve, and never return.

end NTP.Server;
