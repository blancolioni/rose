with Rose.Capabilities;

package Suspended_Holder is

   procedure Create_Server (Launch : Rose.Capabilities.Capability);
   --  Launch a probe with Launch, a launcher of process_probe, have it
   --  count in a region that this process maps too, and suspend it while
   --  it waits for its reply, which is then sent. Write whether the
   --  probe stayed still.

   procedure Start_Server;
   --  Serve Restorable: at each restore, check that the probe is still
   --  suspended, continue it, check that it counts, and suspend it again.
   --  Never returns.

end Suspended_Holder;
