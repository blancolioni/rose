with Rose.Capabilities;

private package Petal.Timing.Trees is

   --  Profile's tree (ADR 0081, section 7; #2414): where the time of a
   --  traced account went, built from the account's trace records alone.
   --
   --  Each process made into the account is a root, and so is petal, which
   --  is charged to the account while it launches each stage. A call that
   --  a server starts to serve for the account, or a page fault, is a node
   --  under the node that its caller had open: the call that the caller
   --  was serving, or the caller itself. The serving's end closes the
   --  node. Calls to the same endpoint under one node are folded into one,
   --  with a count. A node's time is from each call to its end, and its
   --  own time is the cycles that its server ran for it, without the calls
   --  that it made.

   procedure Report (Read_Cap : Rose.Capabilities.Capability);
   --  Read the trace of the account whose Read cap is Read_Cap, and write
   --  the tree. The processes that the launches made are named by the
   --  stages that Petal.Timing launched, in their order.

end Petal.Timing.Trees;
