with Rose.Capabilities;

package Tick_Loop is

   --  Tick's loop (#1719), served through Rose.Server, as dial's face is,
   --  so that tick hears of a restore and sets its timer again (#1378).
   --  The userland run-time system has no delay statement yet (#363).

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability);
   --  Write the time of day on standard output at the start of each
   --  second, through Timer, the timer's Timer interface, and
   --  Rose.Clock, which the generated main has opened (#1455).
   --  Create_Signal makes the signal cap that the timer invokes. Return
   --  when a write fails, as it does when the reader at the other end of
   --  a pipe has gone.

end Tick_Loop;
