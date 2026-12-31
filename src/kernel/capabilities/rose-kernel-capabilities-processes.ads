package Rose.Kernel.Capabilities.Processes is

   Process_Interface_Endpoint : constant Rose.Objects.Endpoint_Index := 1;
   Resume_Process_Endpoint    : constant Rose.Objects.Endpoint_Index := 2;
   Faulted_Process_Endpoint   : constant Rose.Objects.Endpoint_Index := 3;
   --  Endpoint 4 was Kernel_Process.Notify, removed in #1078: signal
   --  caps replace it (ADR 0006). It isn't reused, so a cap to it is
   --  refused as an invalid endpoint.
   Start_Process_Endpoint     : constant Rose.Objects.Endpoint_Index := 5;
   Initial_Cap_Endpoint       : constant Rose.Objects.Endpoint_Index := 6;
   Kill_Process_Endpoint      : constant Rose.Objects.Endpoint_Index := 7;
   Get_Name_Endpoint          : constant Rose.Objects.Endpoint_Index := 8;
   Command_Endpoint_Endpoint  : constant Rose.Objects.Endpoint_Index := 9;
   --  Create the command endpoint of a new process (ADR 0002): the
   --  endpoint id is in data words 0 and 1. The receive cap goes in the
   --  process's next free cap, and the reply is the endpoint cap.
   Signal_Process_Endpoint    : constant Rose.Objects.Endpoint_Index := 10;
   --  A signal cap (ADR 0006, #708): send the process the signal whose
   --  bit is the cap's identifier (Rose.Kernel.Processes.Send_Signal). It
   --  never waits. Its reply is one word: 1 if the process ignores the
   --  signal, which was dropped (#1663), and 0 otherwise, so that the
   --  console can tell whether Ctrl-C reached anything (#1579).
   Named_Signal_Cap_Endpoint  : constant Rose.Objects.Endpoint_Index := 11;
   --  Kernel_Process.Signal_Cap: make a signal cap for the process's
   --  named signal in data word 0, Interrupt or Terminate (ADR 0006,
   --  section 6; #1075).

   Suspend_Process_Endpoint   : constant Rose.Objects.Endpoint_Index := 12;
   Continue_Process_Endpoint  : constant Rose.Objects.Endpoint_Index := 13;
   --  Kernel_Process.Suspend and Continue (ADR 0006, section 3; #1074):
   --  stop the process from being scheduled, whatever it is doing, or
   --  let it go on. The caller never waits for the process, which can't
   --  see, handle or refuse either. They are named Continue, not
   --  Resume, since Resume_Process_Endpoint is mem's resume after a
   --  fault. The kernel's idle process can't be suspended.

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

   procedure Bind
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);
   --  Bind (ADR 0075) on Cap, a Kernel_Process interface cap, from the
   --  kernel's own table of the interface's members.

end Rose.Kernel.Capabilities.Processes;
