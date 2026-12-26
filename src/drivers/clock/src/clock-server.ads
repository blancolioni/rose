with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Clock.Server is

   --  The server of Rose.Core.Clock (ADR 0020). A new version of the
   --  program can take over from a running one (ADR 0032, #1094), with
   --  the time as it was.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The clock's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability;
      Sync            : out Rose.Capabilities.Capability);
   --  Take the install caps, and attach the clock's object, which serves
   --  Clock_Admin and Clock_Sync, whose ancestor is Clock. One that took
   --  over attaches it with the identifiers that clients' caps name.
   --  Return the Clock_Admin cap, the Replaceable cap, Control, and the
   --  Clock_Sync cap (ADR 0072, section 3). Cap_Set_Service is the cap
   --  set server's Constructor, for the handover.

   procedure Start_Server;
   --  Read the RTC, unless this version took over, and serve, and never
   --  return.

end Clock.Server;
