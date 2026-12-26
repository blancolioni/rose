with Interfaces;

with Rose.Words;

package Clock.Sync_Rules is

   pragma Pure;

   --  The corrections that the clock accepts from Clock_Sync (ADR 0072,
   --  section 4). They are the clock's, not ntp's, so that a broken or
   --  replaced ntp can't move the clock past them. Plain arithmetic, so
   --  that they are tested on the host (make test in src/drivers/clock).

   Max_Step_Back : constant Rose.Words.Word_64 := 60_000_000_000;
   --  60 seconds: the furthest a correction moves the clock back while
   --  the time is trusted. Drift takes far longer than that to build up
   --  between polls.

   procedure Check
     (Current  : Rose.Words.Word_64;
      Offset   : Interfaces.Integer_64;
      Floor    : Rose.Words.Word_64;
      Trusted  : Boolean;
      Target   : out Rose.Words.Word_64;
      Accepted : out Boolean);
   --  Current is the real time, Offset the correction to it, and Floor
   --  the real time at the last restore, or 0. Accepted is True, and
   --  Target is Current + Offset, unless Current + Offset is less than
   --  Floor or outside Word_64, or Offset moves the clock back by more
   --  than Max_Step_Back while Trusted. Any step forward is accepted.
   --  When Accepted is False, Target is Current.

end Clock.Sync_Rules;
