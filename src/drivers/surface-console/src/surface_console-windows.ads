with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;
with Rose.Words;

with Rose.Interfaces.Screens.Toolbar_Display;

package Surface_Console.Windows is

   --  Terminal windows on the display server, for the user signed in at
   --  the console (#586). The console supervisor gives the session's caps
   --  when a session starts, and takes them back when it ends. Between
   --  the two, Ctrl+Alt+Return on the display server opens a window and
   --  launches window-terminal on it, in a bank below the session's, which
   --  runs a session of the same user there. The terminal command opens
   --  one too, through the session's Window_Opener (#1270).

   procedure Set_Session
     (User     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Rescind  : Rose.Capabilities.Capability);
   --  The user, the commands, the bank for the windows, and the session's
   --  Rescind_Cap. A session that is still set is ended first.

   procedure Set_Services
     (Clock  : Rose.Capabilities.Capability;
      Timer  : Rose.Capabilities.Capability;
      Rights : Rose.Capabilities.Capability;
      System : Rose.Capabilities.Capability);
   --  The clock, the timer, the rights broker and the system directory.

   procedure Set_Network
     (Hosts  : Rose.Capabilities.Capability;
      Status : Rose.Capabilities.Capability);
   --  The network's Remote_Hosts and Status, or null caps if there is no
   --  network (#1188).

   procedure Set_Resolver (Resolver : Rose.Capabilities.Capability);
   --  dns's Resolver, or the null cap if there is no network (#300).

   procedure Set_Http (Http : Rose.Capabilities.Capability);
   --  http's Network.HTTP, or the null cap if there is no network
   --  (#1382).

   procedure Set_Statistics (Statistics : Rose.Capabilities.Capability);
   --  observe's System_Statistics, or the null cap if observe isn't
   --  running (ADR 0054, section 6; #198).

   procedure Set_Observing (Observing : Rose.Capabilities.Capability);
   --  observe's Observing, or the null cap if observe isn't running
   --  (ADR 0054, section 2; #198).

   procedure Set_Viewing (Viewing : Rose.Capabilities.Capability);
   --  kinds's Viewing_Kind_Table, which a window's petal launches a
   --  kind's viewer from (ADR 0074, section 9), or the null cap.

   procedure Set_Zones (Zones : Rose.Capabilities.Capability);
   --  zones's Time.Zones, which a window's petal gets the user's zone
   --  from (ADR 0079, section 5; #2158), or the null cap.

   procedure Set_Packages (Packages : Rose.Capabilities.Capability);
   --  The packages server's Packages.Installed view of the system's
   --  layer, which a window's petal binds packages' library and state
   --  roles from (ADR 0077, section 2; #2078), or the null cap.

   procedure Set_Random (Random : Rose.Capabilities.Capability);
   --  The random driver's Entropy.Random, which a window's petal
   --  gives the Entropy.Random_Service role (ADR 0016; #1874), or
   --  the null cap.

   procedure Set_Sink (Sink : Rose.Capabilities.Capability);
   --  The random driver's Entropy.Sink, which a window's petal gives
   --  the Entropy.Sink_Service role (ADR 0016, section 4; #1875), or
   --  the null cap.

   procedure Set_User_Packages (Layer : Rose.Capabilities.Capability);
   --  The session user's own layer of packages, a Packages.Maintenance,
   --  which a window's petal gives the Packages.User_Packages role (ADR
   --  0077, section 3; #2083), or the null cap. End_Session forgets it.

   procedure Set_Opener (Opener : Rose.Capabilities.Capability);
   --  The session's Window_Opener, which the console serves, for the
   --  windows' sessions (#1270). End_Session forgets it.

   procedure End_Session;
   --  Take the user's display settings back from the display server, so
   --  that the sign-in page and the next user see the installed ones;
   --  release the windows opened for the session; and forget its caps.

   procedure Give_Overrides;
   --  If a session is started and the console is on the display server,
   --  look for the user's own display settings in their home, and give
   --  them to the display server if there are any (ADR 0068, section 3;
   --  #1326). The console calls this when
   --  the session reaches the display: at Start_Session, and when
   --  Ctrl+Alt+D moves the console onto the display server.

   function Has_Session return Boolean;
   --  A session is set: someone is signed in at the console.

   procedure Start_Session (Terminal : Rose.Capabilities.Capability);
   --  The supervisor has given every cap of the session. Terminal is the
   --  console's own Terminal, which the user's display start script runs
   --  on. If the console is on the display server, run the script.

   procedure Run_Start_Script;
   --  Run the user's display start script, home/package-state/display/
   --  start, if a session is started and the console is on the display
   --  server (ADR 0051, section 6; #1327): launch session for the user,
   --  with no window, on the console's Terminal, and with the session's
   --  Window_Opener, in a bank below the one for the session's windows.
   --  Session's launch completes at once, so the console goes on serving
   --  while the script runs, and opens the windows it asks for. The bank
   --  of the last run is destroyed first. A failure is traced, and
   --  otherwise ignored.

   procedure Open;
   --  Open a window, and launch window-terminal on it. If nobody is signed
   --  in, the console isn't on the display server, the session has as
   --  many windows as it may, or the terminal doesn't start, trace why,
   --  and raise Program_Error.

   procedure Open_Surface (Surface_Cap : out Rose.Capabilities.Capability);
   --  Open a surface for a command, with nothing running on it (#1330).
   --  It counts as one of the session's windows. The console keeps a copy
   --  of Surface_Cap, and releases the surface when the session ends, if
   --  the command's launcher hasn't. It fails as Open does.

   procedure Open_Toolbar_Surface
     (Width       : Rose.Words.Word;
      At_End      : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;
      Surface_Cap : out Rose.Capabilities.Capability);
   --  As Open_Surface, but in the display server's toolbar, Width pixels
   --  wide, at At_End (ADR 0058, #1462). It fails as Open_Surface does,
   --  and if the toolbar hasn't room for Width.

   procedure Open_Window;
   --  Ctrl+Alt+Return, from the display server: Open, and ignore a
   --  failure, which Open has traced.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  Name the session's caps, the opener's and the terminal's, the start
   --  script's bank, and each window's surface, for a new version of the
   --  console to take over (#1094). Nothing else is written: Stream is
   --  for a later format.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  Take the caps that Write_State named, and open each window's
   --  surface again. A surface that can't be opened is forgotten.

end Surface_Console.Windows;
