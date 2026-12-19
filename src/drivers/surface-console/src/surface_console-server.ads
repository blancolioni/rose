with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Surface_Console.Server is

   --  The server of Rose.Core.Surface_Console: the persistent console on
   --  a surface. A new version of the program can take over from a
   --  running one (ADR 0032, #1094), with the console's screens, its
   --  modes, its lock, the display server and the session's windows.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The console's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format, or a cap it needs is missing.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Console         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Take the install caps, and attach the console's objects: fresh, on
   --  the screen's surface, or, if this version took over, as the old
   --  version left them, with the identifiers that clients' caps name,
   --  and on the surface that it was on. Return the console's
   --  Session_Console cap, and its Replaceable cap, Control.
   --  Cap_Set_Service is the cap set server's Constructor, for the
   --  handover.

   procedure Start_Server;
   --  Serve, and never return.

end Surface_Console.Server;
