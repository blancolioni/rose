with Suspended_Holder;

procedure Rose.Core.Hold_Suspended
  (Probe_Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the probe is suspended, and then it runs
   --  Suspended_Holder.Start_Server, which never returns.

   Suspended_Holder.Create_Server (Probe_Launch.Launch_Cap);
end Rose.Core.Hold_Suspended;
