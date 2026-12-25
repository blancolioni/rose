with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Zones_Server is

   --  The server of Rose.Core.Zones: the zones of the tz database, by name
   --  (ADR 0079, section 4), served through Time.Zones, each zone as a
   --  Time.Zone. A new version of the program can take over from a
   --  running one (ADR 0032), with the zones it has given out.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The zones given out, for a new version or a save.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The zones of the version that this one takes over from, which the
   --  main reads before it calls the command. Their files are read again,
   --  from the library that Create_Server is given, when each is first
   --  asked for.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Settings        : Rose.Capabilities.Capability;
      Zones           : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Keep Library, the library's Files.Directory, read-only, and
   --  Settings, the Writable_Directory of its rose-core/settings, and
   --  attach Time.Zones, Time.Zones_Admin and any zones taken over, with
   --  the identifiers that the state had. Return the Time.Zones cap, the
   --  Time.Zones_Admin cap, Admin, and the Replaceable cap, Control.
   --  Cap_Set_Service is the cap set server's Constructor, for the
   --  handover. Without Settings, Set_System_Zone fails.

   procedure Start_Server;
   --  Serve, and never return.

end Zones_Server;
