with Timer_Holder;

procedure Rose.Core.Hold_Timer
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the first timer is set, and then it runs Timer_Holder.Start_Server,
   --  which never returns.

   Timer_Holder.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Timer         => Timer_Service.Timer_Cap);
end Rose.Core.Hold_Timer;
