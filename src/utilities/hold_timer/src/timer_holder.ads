with Rose.Capabilities;

package Timer_Holder is

   --  Keep a timer set across a restore, and say each time the process
   --  is restored whether the timer fires again (#1378). Between
   --  expiries, wait in Rose.Timer_Waits, which only a restore ends, and
   --  say when it does (#2440).

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability);
   --  Make a signal cap with Create_Signal, and set a timer through
   --  Timer, the timer's Timer interface, that invokes it. Set the timer
   --  again each time it fires. Serve Restorable, so that the kernel
   --  says when the process is restored.

   procedure Start_Server;
   --  Serve. It does not return.

end Timer_Holder;
