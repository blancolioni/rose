with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Kinds_Server is

   --  The server of Rose.Core.Kinds: one table of the kinds of file
   --  (ADR 0047, section 1), and of their viewers (ADR 0074, section 9),
   --  served through Files.Viewing_Kind_Registry. A new version of the
   --  program can take over from a running one (ADR 0032), with the
   --  table.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The table, for a new version or a save.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The table of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if a
   --  kind's launch cap is missing, as it is from a saved state.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Registry        : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Attach the table, which is empty unless this version took over,
   --  with the identifier that the state had, and return its
   --  Viewing_Kind_Registry cap, and its Replaceable cap, Control.
   --  Cap_Set_Service
   --  is the cap set server's Constructor, for the handover.

   procedure Start_Server;
   --  Serve, and never return.

end Kinds_Server;
