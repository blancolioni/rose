with Rose.Capabilities;

package Supervisor_Loop is

   --  The console supervisor (#512, #526): login, then the user's
   --  session, then login again, for as long as the system runs.

   procedure Create_Server
     (Console  : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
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
      Sink     : Rose.Capabilities.Capability;
      Accounting : Rose.Capabilities.Capability;
      Auth     : Rose.Capabilities.Capability;
      Sessions : Rose.Capabilities.Capability;
      Lock     : Rose.Capabilities.Capability;
      Layers   : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability);
   --  Keep the caps that login and the sessions are given: the console's
   --  Terminal, the command registry, the timer, the clock, the rights
   --  broker, the system directory, the network's Remote_Hosts and
   --  Status (#1188) and dns's Resolver (#300), which are null if there
   --  is no network, observe's System_Statistics (ADR 0054, section 6;
   --  #198) and Observing (section 2), which are null if observe isn't
   --  running, kinds's Viewing_Kind_Table (ADR 0074, section 9), which
   --  petal launches a kind's viewer from, or null, zones's Time.Zones,
   --  which petal gets the user's zone from (ADR 0079, section 5), or
   --  null, the random driver's Entropy.Random, which petal gives the
   --  Entropy.Random_Service role (ADR 0016; #1874), or null, the
   --  packages server's Packages.Installed view of the system's layer,
   --  which petal binds packages' library and state roles from (ADR
   --  0077, section 2; #2078), or null, its Entropy.Sink, for the
   --  Entropy.Sink_Service role (#1875), or null, the kernel cap that
   --  makes accounts, for petal's Processes.Accounting_Service (ADR 0081,
   --  section 5; #2365), or null, and auth.
   --  Sessions is the console's
   --  Session_Console, which is given each session's caps so that it can
   --  open windows for it (#586), or null. Lock is the lock process's
   --  Session_Lock, which is told the user of each session (#507), or
   --  null. Layers is packages' User_Layers, which gives each session's
   --  user's own layer of packages (ADR 0077, section 2; #2083), or null:
   --  then sessions get the system's packages. Serve Restorable and
   --  Supervisor, whose interface cap is Control.

   procedure Start_Server
     with No_Return;
   --  Wait for Restored or Start, and then run login and sessions at the
   --  console. It does not return.

end Supervisor_Loop;
