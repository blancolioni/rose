with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Terminal_Server is

   --  A text terminal in a window of the display server (#586). A new
   --  version of the program can take over from a running one (ADR 0032,
   --  #1094), with its cells, its window and its session.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The terminal's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Surface  : Rose.Capabilities.Capability;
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
      Viewing  : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Random   : Rose.Capabilities.Capability;
      Packages : Rose.Capabilities.Capability;
      Layer    : Rose.Capabilities.Capability;
      Sink     : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability);
   --  Draw on Surface, serve a Terminal there, and launch session, which
   --  runs User's first program on it with Commands, Clock, Timer, Rights,
   --  System, the network's Hosts and Status (#1188), dns's Resolver
   --  (#300), http's Network.HTTP (#1382), observe's System_Statistics
   --  and Observing (#198), kinds's Viewing_Kind_Table (ADR 0074,
   --  section 9), zones's Time.Zones (ADR 0079, section 5), the random
   --  driver's Entropy.Random (ADR 0016; #1874) and Entropy.Sink
   --  (#1875), the packages server's Packages.Installed (#2078), the
   --  user's own layer of packages, Layer, which may be null (#2083), the
   --  console's
   --  Window_Opener for the session (#1270), and the Create_Signal cap. If
   --  the session can't start, say so, release Surface, and end. One that
   --  took over attaches the Terminal and the window with the identifiers
   --  that the session's caps name, and draws the old version's cells on
   --  Surface: the session is running already. Return the Replaceable
   --  cap, Control. Cap_Set_Service is the cap set server's Constructor,
   --  for the handover.

   procedure Start_Server;
   --  Serve the Terminal, and the window that the session releases.

end Terminal_Server;
