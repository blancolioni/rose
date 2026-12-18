with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Screen_Server is

   --  The server of Rose.Core.Screen: the whole screen as one surface
   --  (ADR 0022, #582). A new version of the program can take over from a
   --  running one (ADR 0032, #1094), with the surface's buffer, its
   --  events and its holder's signal cap.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The screen's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format, or a buffer's caps are missing.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Surface         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Set up the framebuffer and the surface's buffer, and attach the
   --  surface and its events: fresh, or, if this version took over, as
   --  the old version left them, with the identifiers that clients' caps
   --  name. Return the surface's Screen cap, and its Replaceable cap,
   --  Control. Cap_Set_Service is the cap set server's Constructor, for
   --  the handover.

   procedure Start_Server;
   --  Serve, and never return.

end Screen_Server;
