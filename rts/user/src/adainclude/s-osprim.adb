with Ada.Unchecked_Conversion;

with Rose.Clock_Source;
with Rose.Words;

package body System.OS_Primitives is

   pragma Assert (Duration'Size = 64 and then Duration'Small = 1.0E-9);
   --  So that a count of nanoseconds is the representation of a Duration.

   function To_Duration is new Ada.Unchecked_Conversion
     (Rose.Words.Word_64, Duration);

   function To_Nanoseconds is new Ada.Unchecked_Conversion
     (Duration, Rose.Words.Word_64);

   -----------
   -- Clock --
   -----------

   function Clock return Duration is
   begin
      return To_Duration (Rose.Clock_Source.Realtime);
   end Clock;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      null;
   end Initialize;

   -----------------
   -- Timed_Delay --
   -----------------

   procedure Timed_Delay (Time : Duration; Mode : Integer) is
      use type Rose.Words.Word_64;
   begin

      --  Without a clock and a timer, Wait_Until raises Program_Error,
      --  and says which roles the program needs.

      if not Rose.Clock_Source.Can_Wait then
         Rose.Clock_Source.Wait_Until (0);
      end if;

      declare
         Now : constant Rose.Words.Word_64 := Rose.Clock_Source.Monotonic;

         function After (Interval : Duration) return Rose.Words.Word_64
         is (if Interval <= 0.0 then Now
             elsif Rose.Words.Word_64'Last - Now
               < To_Nanoseconds (Interval)
             then Rose.Words.Word_64'Last
             else Now + To_Nanoseconds (Interval));
         --  The monotonic time Interval from now.

      begin

         --  A deadline on the calendar becomes one on the monotonic clock,
         --  which a change to the real time doesn't move. One that passed
         --  while the system was down ends at once (ADR 0043, section 4).

         case Mode is
            when Relative =>
               Rose.Clock_Source.Wait_Until (After (Time));
            when Absolute_Calendar =>
               Rose.Clock_Source.Wait_Until (After (Time - Clock));
            when others =>
               Rose.Clock_Source.Wait_Until
                 (if Time <= 0.0 then 0 else To_Nanoseconds (Time));
         end case;
      end;
   end Timed_Delay;

end System.OS_Primitives;
