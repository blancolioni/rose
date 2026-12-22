with Rose.Clock;
with Thread_Holder;

procedure Rose.Core.Hold_Threads
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Held          : in out Rose.Interfaces.Open_Hold.Open_Hold_Object'Class)
is
begin
   --  The threads' delays read the clock through Rose.Clock.

   Rose.Clock.Open (Clock_Service.Clock_Cap);

   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the threads are created, and then it runs Thread_Holder
   --  .Start_Server, which never returns.

   Thread_Holder.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Timer         => Timer_Service.Timer_Cap,
      Held          => Held.Open_Hold_Cap);
end Rose.Core.Hold_Threads;
