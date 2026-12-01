with Rose.Capabilities;

package Surface_Console.Windows is

   --  Terminal windows on the display server, for the user signed in at
   --  the console (#586). The console supervisor gives the session's caps
   --  when a session starts, and takes them back when it ends. Between
   --  the two, Ctrl+Alt+Return on the display server opens a window and
   --  launches terminal on it, in a bank below the session's, which runs
   --  a session of the same user there.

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

   procedure End_Session;
   --  Release the windows opened for the session, and forget its caps.

   procedure Open_Window;
   --  Ctrl+Alt+Return, from the display server: open a window, and launch
   --  terminal on it. Nothing opens if nobody is signed in, or if the
   --  console isn't on the display server; the console traces why.

end Surface_Console.Windows;
