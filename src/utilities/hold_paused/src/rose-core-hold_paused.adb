with Paused_Holder;

procedure Rose.Core.Hold_Paused
  (Probe_Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the probe's pausable call waits, and then it runs
   --  Paused_Holder.Start_Server, which never returns.

   Paused_Holder.Create_Server (Probe_Launch.Launch_Cap);
end Rose.Core.Hold_Paused;
