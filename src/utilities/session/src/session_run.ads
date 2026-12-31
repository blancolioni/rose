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
      Startup  : String;
      Interactive : Boolean);
   --  Keep the caps and arguments that Run needs: Layer is the user's
   --  own layer of packages, for petal's Packages.User_Packages role
   --  (#2083), and may be null. The launch completes
   --  after this, and before anything calls the terminal, which is
   --  waiting for it.

   procedure Run;
   --  Launch User's first program on Console, with Startup and
   --  Interactive, wait for it to end, and release Window, which ends the
   --  terminal, and this with it. With no window, as for the display
   --  start script (#1327), there is nothing to release.

end Session_Run;
