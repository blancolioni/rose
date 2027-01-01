with Rose.Capabilities;

package Paused_Holder is

   procedure Create_Server (Launch : Rose.Capabilities.Capability);
   --  Launch a probe with Launch, a launcher of process_probe, have it
   --  make a pausable call to this process, with a region that both map,
   --  and take the call without answering it. Write whether the call
   --  waits.

   procedure Start_Server;
   --  Serve Restorable: at the first restore, check that the probe heard
   --  of it while its call waited, then reply, and check that the call
   --  returns the reply. Never returns.

end Paused_Holder;
