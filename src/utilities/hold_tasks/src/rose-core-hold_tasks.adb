with Task_Holder;

procedure Rose.Core.Hold_Tasks
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class)
is
   pragma Unreferenced (Create_Signal, Timer_Service, Clock_Service);
begin
   --  The generated main has given Create_Endpoint and Create_Signal to
   --  Use_Capabilities, Standard_Output to Ada.Text_IO, and the clock and
   --  the timer to Rose.Threads, through Rose.Clock and Rose.Timer (#363),
   --  which the tasks' delays need: so the tasks are created here, not
   --  when the program elaborates. The launch call completes once they
   --  are, and then it runs Task_Holder.Start_Server, which never returns.

   Task_Holder.Create_Server;
end Rose.Core.Hold_Tasks;
