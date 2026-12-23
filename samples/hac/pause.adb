--  Wait a quarter of a second with delay, which waits on hac's timer
--  role (#363), and check on the clock that it did.

with HAT;

procedure Pause is
  use HAT;
  Quarter : constant Duration := 0.25;
  Start   : constant Time := Clock;
begin
  delay Quarter;
  if Real (Clock - Start) >= Real (Quarter) then
    Put_Line ("HAC waited a quarter of a second");
  else
    Put_Line ("HAC did not wait");
  end if;
end Pause;
