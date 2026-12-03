with Rose.Capabilities;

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

   procedure Set_Opener (Opener : Rose.Capabilities.Capability);
   --  The session's Window_Opener, which the console serves, for the
   --  windows' sessions (#1270). End_Session forgets it.

   procedure End_Session;
   --  Release the windows opened for the session, and forget its caps.

   function Has_Session return Boolean;
   --  A session is set: someone is signed in at the console.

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

   procedure Open_Window;
   --  Ctrl+Alt+Return, from the display server: Open, and ignore a
   --  failure, which Open has traced.

end Surface_Console.Windows;
