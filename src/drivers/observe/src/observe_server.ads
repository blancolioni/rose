with Rose.Capabilities;

package Observe_Server is

   --  The server of Rose.Core.Observe (ADR 0054, section 6). It answers
   --  each question by asking its sources then: the kernel's process
   --  table, through the Process_Readings cap, and mem's and the store's
   --  observer interfaces. It keeps nothing between calls.

   procedure Create_Server
     (Process_Readings : Rose.Capabilities.Capability;
      Memory_Observer  : Rose.Capabilities.Capability;
      Store_Observer   : Rose.Capabilities.Capability;
      Statistics       : out Rose.Capabilities.Capability);
   --  Keep the three sources, and return the System_Statistics cap.

   procedure Start_Server;
   --  Serve, for good.

end Observe_Server;
