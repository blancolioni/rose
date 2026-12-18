with Tick_Loop;

procedure Rose.Core.Tick
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class)
is
begin
   Tick_Loop.Run
     (Create_Signal => Create_Signal.Cap_Cap,
      Clock         => Clock_Service.Clock_Cap,
      Timer         => Timer_Service.Timer_Cap);
end Rose.Core.Tick;
