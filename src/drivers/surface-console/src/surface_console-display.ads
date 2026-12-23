with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;
with Rose.Words;

with Rose.Interfaces.Screens.Toolbar_Display;

package Surface_Console.Display is

   --  The console's move onto the display server and back (ADR 0022,
   --  #655). Ctrl+Alt+D launches the display server, trellis, on the
   --  screen's surface, in a bank below the console's own, and moves the
   --  console onto a surface of trellis's. Ctrl+Alt+D again moves the
   --  console back onto the screen, and ends trellis by destroying its
   --  bank, unless other surfaces of trellis are open. Nothing is stored:
   --  trellis is in the console's bank tree, so a checkpoint holds it,
   --  and a restore brings it back, with the console on its surface.

   --  The console finds the display server by its name, trellis, in the
   --  registry, each time it launches it (ADR 0077, section 8, #2080). A
   --  system without trellis there is text-only.

   --  With a framebuffer, Rose installs in graphical mode (ADR 0067,
   --  section 1): once the console has the cap set server, the registry,
   --  the display settings and the system directory, which come in that
   --  order at install, it moves onto the display server, if the registry
   --  has one, before init launches the lock process and the supervisor.
   --  It does so only once. If the display server doesn't start, the
   --  console stays on the screen.

   procedure Set_Server
     (Server          : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability);
   --  The display server's Launch cap, and the cap set server's
   --  Constructor, from the retired Set_Display_Server. The console
   --  launches through Server only while it has no registry
   --  (Set_Commands).

   procedure Set_Commands (Commands : Rose.Capabilities.Capability);
   --  The registry's Commands, a Commands.Lookup, in which the console
   --  finds the display server each time it launches it. Init gives it
   --  at install, and the update boot gives it again. Until then, and
   --  without a Set_Server, Toggle says that there is no display server.

   procedure Set_Cap_Set_Service
     (Cap_Set_Service : Rose.Capabilities.Capability);
   --  The cap set server's Constructor, which the display server is
   --  given. The installer gives it once it has launched the cap set
   --  server.

   procedure Set_Settings (Settings : Rose.Capabilities.Capability);
   --  The display's default settings, a Tree (ADR 0051, section 4), which
   --  the display server is given each time it is launched. Init gives
   --  them once it has made the library. Until then, the display server
   --  is given none.

   procedure Set_System (System : Rose.Capabilities.Capability);
   --  The system directory, a Fixed_Directory, from whose library entry
   --  the display server's library roles are bound each time it is
   --  launched (ADR 0062, #1523). Init gives it once it has made the
   --  library. Until then, Toggle says that there is no system
   --  directory.

   procedure Lock;
   --  Lock the display server, if the console is on it and it has a
   --  sign-in surface: show the sign-in surface alone (ADR 0067, section
   --  2). Nothing happens if it is locked already.

   procedure Unlock;
   --  Unlock the display server, if the console is on it: someone has
   --  signed in.

   procedure Toggle;
   --  Ctrl+Alt+D: move onto the display server if the console is on the
   --  screen, and back if it isn't. The console says why if it can't.

   function On_Display return Boolean;

   function Display_Server return Rose.Capabilities.Capability;
   --  The display server's Display, while the console is on it, or null.

   function Cap_Set_Service return Rose.Capabilities.Capability;
   --  The cap set server's Constructor, which Set_Server gave, or null:
   --  each window-terminal is given it too, for its handover (#1094).

   function Sign_In_Surface return Rose.Capabilities.Capability;
   --  The display server's sign-in surface (ADR 0067, section 3), while
   --  the console is on it, or null. The console makes it with
   --  Display_Lock.Create_Lock_Surface when it launches the display
   --  server, at the size of the display settings sign-in/width and
   --  sign-in/height, and keeps it while the display server runs. The
   --  console's own surface is an ordinary window. The display server
   --  shows the sign-in surface alone, centred over the background, while
   --  the display is locked: at every restore, and when the console locks
   --  it.

   procedure Create_Surface (Surface_Cap : out Rose.Capabilities.Capability);
   --  A new surface of the display server, asked for as big as the screen,
   --  which the layout cuts down (#586, #1330). It raises if the console
   --  isn't on the display server, or if the server has no room.

   procedure Create_Toolbar_Surface
     (Width       : Rose.Words.Word;
      At_End      : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;
      Surface_Cap : out Rose.Capabilities.Capability);
   --  A new surface in the display server's toolbar, Width pixels wide, at
   --  At_End (ADR 0058). It raises as Create_Surface does, and if the
   --  toolbar hasn't room for Width.

   procedure Set_Requests (Signal : Rose.Capabilities.Capability);
   --  Signal is the console's signal cap for Ctrl+Alt+Return (#586),
   --  which the display server is given each time it is launched.
   --  The console is on a surface of the display server.

   procedure Set_Overrides (Overrides : Rose.Capabilities.Capability);
   --  Give the display server the signed-in user's own settings, a Tree,
   --  or none if Overrides is null, if the console is on it (ADR 0068,
   --  section 3; #1326). The cap stays the caller's. A failure is traced.

   procedure Set_Sign_Out (Signal : Rose.Capabilities.Capability);
   procedure Set_Text_Mode (Signal : Rose.Capabilities.Capability);
   --  The console's signal caps for Shift+Ctrl+Alt+Q and Ctrl+Alt+D on
   --  the display server (#1715), which it is given each time it is
   --  launched.

   procedure Show_Own_Window (Shown : Boolean);
   --  Give the console a window of its own on the display server, or
   --  take it away, if the console is on the display server (#1715).
   --  Signing in there takes it away, so that signing in opens no
   --  terminal, and the user's start script or Ctrl+Alt+Return opens
   --  what they want; the console is then on no surface, and what is
   --  written to it is kept, and shown when it moves back onto the
   --  screen. Signing out gives it back, behind the sign-in page, so that
   --  an install can be followed. Ctrl+Alt+D onto the display server
   --  always gives it one: the user takes the console's terminal there.

   function Own_Window_Surface return Rose.Capabilities.Capability;
   --  The console's own window on the display server, or null.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  Write whether the console has moved onto the display server at
   --  install, and name each cap that it holds for the display server,
   --  for a new version of the console to take over (#1094).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  Read what Write_State wrote, and take the caps that it named. If
   --  the console is on the display server, its Display is opened again.

end Surface_Console.Display;
