--  Waiting on the timer.  restore-install has the timer (Timer_Cap), and
--  waits on it while it asks the person installing (Restore.Ask, #836)
--  and while it replaces the restored servers (Restore.Replacing).  A
--  wait lets the processes that run at a lower priority run.

with Rose.Words;

package Restore.Timer is

   function Has_Timer return Boolean;
   --  True if this server has the timer and can make the signal cap that
   --  the timer invokes, as restore-install does.

   procedure Wait (Milliseconds : Rose.Words.Word);
   --  Wait for the timer (#1073).  Only if Has_Timer.

end Restore.Timer;
