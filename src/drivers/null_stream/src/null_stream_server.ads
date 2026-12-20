with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Null_Stream_Server is

   --  The server of Rose.Core.Null_Stream (ADR 0035, section 4): one
   --  Stream, which reads as empty and discards what is written to it,
   --  and one Writable_Directory, which has no entries and refuses every
   --  change (ADR 0040, section 5). A new version of the program can take
   --  over from a running one (ADR 0032, #1094), with both objects and
   --  their times.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The server's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Null_Directory  : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Attach the stream and the directory, and return their caps, and
   --  the Replaceable cap, Control. The directory's times are now, by
   --  Clock, or 0 if it is null. One that took over attaches them with
   --  the identifiers that clients' caps name, and keeps the old
   --  version's times. Cap_Set_Service is the cap set server's
   --  Constructor, for the handover.

   procedure Start_Server;
   --  Serve it, for good.

end Null_Stream_Server;
