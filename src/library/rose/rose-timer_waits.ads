with Rose.Words;

with Rose.Interfaces.Time.Timer;

package Rose.Timer_Waits is

   --  Waiting for the timer, for a program that does nothing else while
   --  it waits, such as login after a wrong password (#1073).

   Wait_Bit : constant := 8;
   --  The signal bit that Wait gives the timer. A program that uses Wait
   --  can't use this bit for anything else, and its other bits are
   --  discarded if they arrive while it waits.

   procedure Wait
     (Timer        : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
      Milliseconds : Rose.Words.Word);
   --  Set a timer of Milliseconds, and return when it fires. The timer
   --  signals a cap for Wait_Bit (ADR 0006, section 7), so the expiry
   --  isn't lost even if it comes before Wait receives. Return early if
   --  the process is restored while it waits: the timer is a boot
   --  module, which loses its timers at every restore (#1378), and the
   --  kernel gives a restored process the Restored bit (#2440). Raises
   --  Program_Error if the program has no Create_Signal cap, or no
   --  Create_Endpoint cap.

end Rose.Timer_Waits;
