with Rose.Capabilities;

package Terminal_Server is

   --  A text terminal in a window of the display server (#586).

   procedure Create_Server
     (Surface  : Rose.Capabilities.Capability;
      User     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Http     : Rose.Capabilities.Capability;
      Stats    : Rose.Capabilities.Capability;
      Observe  : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability);
   --  Draw on Surface, serve a Terminal there, and launch session, which
   --  runs User's first program on it with Commands, Clock, Timer, Rights,
   --  System, the network's Hosts and Status (#1188), dns's Resolver
   --  (#300), http's Network.HTTP (#1382), observe's System_Statistics
   --  and Observing (#198), the console's
   --  Window_Opener for the session (#1270), and the Create_Signal cap. If
   --  the session can't start, say so, release Surface, and end.

   procedure Start_Server;
   --  Serve the Terminal, and the window that the session releases.

end Terminal_Server;
