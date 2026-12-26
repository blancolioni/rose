with Ada.Text_IO;

with Interfaces;

with Rose.Words;

with Clock.Sync_Rules;

--  Host test of Clock.Sync_Rules (make test in src/drivers/clock): the
--  corrections that Clock_Sync accepts (ADR 0072, section 4).

procedure Clock_Sync_Rules_Test is

   use Interfaces;
   use Rose.Words;

   Second : constant Integer_64 := 1_000_000_000;
   Now    : constant Word_64 := 1_798_273_608_000_000_000;
   --  2026-12-26, in nanoseconds since 1970.

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Message : String);

   procedure Expect
     (Message  : String;
      Current  : Word_64;
      Offset   : Integer_64;
      Floor    : Word_64;
      Trusted  : Boolean;
      Accepted : Boolean);
   --  Check that the correction is accepted or refused as Accepted says,
   --  and that Target is Current + Offset or Current.

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Message);
      end if;
   end Check;

   procedure Expect
     (Message  : String;
      Current  : Word_64;
      Offset   : Integer_64;
      Floor    : Word_64;
      Trusted  : Boolean;
      Accepted : Boolean)
   is
      Target : Word_64;
      Result : Boolean;
   begin
      Clock.Sync_Rules.Check
        (Current, Offset, Floor, Trusted, Target, Result);
      Check (Result = Accepted, Message);
      if Accepted then
         Check ((if Offset >= 0
                 then Target = Current + Word_64 (Offset)
                 else Target = Current - Word_64 (-Offset)),
                Message & ": target");
      else
         Check (Target = Current, Message & ": target unchanged");
      end if;
   end Expect;

begin
   Expect ("no change", Now, 0, 0, True, True);
   Expect ("forward, trusted", Now, 5 * Second, 0, True, True);
   Expect ("far forward, trusted", Now, 86_400 * Second, 0, True, True);
   Expect ("forward from a held clock", Now, 3_600 * Second, Now, False,
           True);

   Expect ("back 60 s, trusted", Now, -60 * Second, 0, True, True);
   Expect ("back 60 s and 1 ns, trusted", Now, -60 * Second - 1, 0, True,
           False);
   Expect ("back an hour, untrusted", Now, -3_600 * Second, 0, False,
           True);
   Expect ("back a year, untrusted", Now, -31_536_000 * Second, 0, False,
           True);

   Expect ("down to the floor", Now, -10 * Second, Now - 10 * 10 ** 9,
           False, True);
   Expect ("below the floor, untrusted", Now, -10 * Second - 1,
           Now - 10 * 10 ** 9, False, False);
   Expect ("below the floor, trusted", Now, -1, Now, True, False);
   Expect ("forward but below the floor", Now, 5 * Second,
           Now + 10 * 10 ** 9, False, False);

   Expect ("before 1970", 5 * 10 ** 9, -6 * Second, 0, False, False);
   Expect ("to 1970", 5 * 10 ** 9, -5 * Second, 0, False, True);
   Expect ("past the end of Word_64", Word_64'Last - 1, 2, 0, True, False);
   Expect ("to the end of Word_64", Word_64'Last - 1, 1, 0, True, True);
   Expect ("Integer_64'First", Now, Integer_64'First, 0, False, False);
   Expect ("Integer_64'Last", Now, Integer_64'Last, 0, True, True);

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("clock sync rules: ok");
   else
      Ada.Text_IO.Put_Line
        ("clock sync rules:" & Natural'Image (Failures) & " failed");
      raise Program_Error;
   end if;
end Clock_Sync_Rules_Test;
