with Thread_Holder;

procedure Rose.Core.Hold_Threads
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Held          : in out Rose.Interfaces.Open_Hold.Open_Hold_Object'Class)
is
   pragma Unreferenced (Create_Signal, Timer_Service, Clock_Service);
begin
   --  The generated main has given Create_Endpoint and Create_Signal to
   --  Use_Capabilities, Standard_Output to Ada.Text_IO, and the clock and
   --  the timer to Rose.Threads, through Rose.Clock and Rose.Timer (#363).
   --  The launch call completes once the threads are created, and then it
   --  runs Thread_Holder.Start_Server, which never returns.

   Thread_Holder.Create_Server (Held => Held.Open_Hold_Cap);
end Rose.Core.Hold_Threads;
