with Rose.Capabilities;

package Session_Run is

   --  A user's session in a terminal window (#586): the user's first
   --  program, run on the terminal, as the console supervisor runs it at
   --  the console.

   procedure Keep
     (Console  : Rose.Capabilities.Capability;
      User     : Rose.Capabilities.Capability;
      Window   : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability);
   --  Keep the caps that Run needs. The launch completes after this, and
   --  before anything calls the terminal, which is waiting for it.

   procedure Run;
   --  Launch User's first program on Console, wait for it to end, and
   --  release Window, which ends the terminal, and this with it.

end Session_Run;
