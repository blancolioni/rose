with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Observe_Server is

   --  The server of Rose.Core.Observe (ADR 0054, section 6). It answers
   --  each question by asking its sources then: the kernel's process
   --  table and each process's caps, through the Process_Readings and
   --  Process_Caps caps, and mem's and the store's observer interfaces.
   --  It keeps nothing between calls but the scope of each observer and
   --  tracer it has given out. A tracer sets processes' trace flags
   --  through the kernel's Process_Trace cap (ADR 0083, section 2). A
   --  new version of the program can take over from a running one (ADR
   --  0032, #1094), with those observers and tracers.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The server's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service  : Rose.Capabilities.Capability;
      Process_Readings : Rose.Capabilities.Capability;
      Process_Caps     : Rose.Capabilities.Capability;
      Process_Trace    : Rose.Capabilities.Capability;
      Memory_Observer  : Rose.Capabilities.Capability;
      Store_Observer   : Rose.Capabilities.Capability;
      Log_Observer     : Rose.Capabilities.Capability;
      Statistics       : out Rose.Capabilities.Capability;
      Observing        : out Rose.Capabilities.Capability;
      Control          : out Rose.Capabilities.Capability);
   --  Keep the six sources, and return the System_Statistics, Observing
   --  and Replaceable caps. One that took over attaches its objects, and
   --  the observers that the old version gave out, with the identifiers
   --  that holders' caps name. Cap_Set_Service is the cap set server's
   --  Constructor, for the handover. Process_Trace is the kernel's cap
   --  that sets trace flags (ADR 0083, section 2), which the tracers use,
   --  or the null cap, for a version that took over from one launched
   --  without it.

   procedure Start_Server;
   --  Serve, for good.

end Observe_Server;
