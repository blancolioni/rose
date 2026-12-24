with Ada.Calendar.Formatting;
with Ada.Calendar.Time_Zones;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;

with Rose.Capabilities;
with Rose.Clock;
with Rose.Words;
with Rose.Zone_Source;

with Tests.Registry;

package body Tests.Ada_Calendar is

   use Rose.Words;
   use type Rose.Capabilities.Capability;
   use type Ada.Calendar.Time_Zones.Time_Offset;

   function To_Word is new Ada.Unchecked_Conversion (Duration, Word_64);
   --  A Duration is a count of nanoseconds (see System.OS_Primitives).

   Tick : constant Word_64 := 10_000_150;
   --  Nanoseconds in a tick.

   One_Second : constant := 1_000_000_000;

   Spring : constant Word_64 := 1_774_746_000 * One_Second;
   Autumn : constant Word_64 := 1_792_890_000 * One_Second;
   --  When the stand-in zone below changes: 2026-03-29 and 2026-10-25,
   --  at 01:00 UTC, as Europe/Amsterdam does.

   Zone_Calls : Natural := 0;
   Zone_Fails : Boolean := False;
   --  How often the stand-in zone was asked, and whether it fails.

   procedure Stand_In_Zone
     (At_Time    : Word_64;
      Offset     : out Integer;
      Until_Time : out Word_64;
      Success    : out Boolean);
   --  A zone one hour east of UTC, two in summer, which Rose.Zone_Source
   --  asks as it asks a Time.Zone_Service role's zone (#2157).

   function Zone_Test return Boolean;
   --  Local time with the stand-in zone, and without a zone.

   -----------------------
   -- Ada_Calendar_Test --
   -----------------------

   function Ada_Calendar_Test return Boolean is
      use Ada.Calendar;

      Passed : Boolean := True;

      procedure Round_Trip
        (Year    : Year_Number;
         Month   : Month_Number;
         Day     : Day_Number;
         Seconds : Day_Duration);
      --  Check that a date survives Time_Of and Split.

      procedure Round_Trip
        (Year    : Year_Number;
         Month   : Month_Number;
         Day     : Day_Number;
         Seconds : Day_Duration)
      is
         Y : Year_Number;
         M : Month_Number;
         D : Day_Number;
         S : Day_Duration;
      begin
         Split (Time_Of (Year, Month, Day, Seconds), Y, M, D, S);
         if Y /= Year or else M /= Month or else D /= Day or else S /= Seconds
         then
            Passed := False;
            Ada.Text_IO.Put (": round trip");
         end if;
      end Round_Trip;

   begin
      Ada.Text_IO.Put ("Ada.Calendar test");

      --  Leap days, the end of a year, and a century that isn't a leap
      --  year (so Feb 28 is followed by March).

      Round_Trip (2000, 2, 29, 0.0);
      Round_Trip (2024, 2, 29, 86_399.5);
      Round_Trip (2026, 12, 31, 86_399.0);
      Round_Trip (2100, 2, 28, 43_200.25);
      Round_Trip (2100, 3, 1, 0.0);
      Round_Trip (1970, 1, 1, 0.0);
      Round_Trip (2399, 12, 31, 1.0);

      for Year in 1980 .. 2060 loop
         for Month in 1 .. 12 loop
            Round_Trip (Year, Month, 1, 61.0);
            Round_Trip (Year, Month, 28, 3_600.0);
         end loop;
      end loop;

      if Time_Of (2024, 2, 29) - Time_Of (2024, 2, 28) /= 86_400.0 then
         Passed := False;
         Ada.Text_IO.Put (": a day");
      end if;

      --  Run_Self_Tests has no Time.Zone_Service role, so every time is
      --  UTC, and it is written as such.

      if Rose.Zone_Source.Has_Source then
         Passed := False;
         Ada.Text_IO.Put (": a zone without the role");
      end if;

      if Ada.Calendar.Time_Zones.UTC_Time_Offset (Time_Of (2026, 10, 30))
        /= 0
      then
         Passed := False;
         Ada.Text_IO.Put (": time zone");
      end if;

      if Ada.Calendar.Formatting.Image (Time_Of (2026, 10, 30, 45_296.0))
        /= "2026-10-30 12:34:56"
      then
         Passed := False;
         Ada.Text_IO.Put (": image");
      end if;

      --  Clock reads the same clock as Rose.Clock, so it is between two
      --  of its readings, to within a tick, and never goes back.

      if Tests.Registry.Clock = Rose.Capabilities.Null_Capability then
         Passed := False;
         Ada.Text_IO.Put (": no clock");
      else
         if not Rose.Clock.Is_Open then
            Rose.Clock.Open (Tests.Registry.Clock);
         end if;

         declare
            Epoch  : constant Time := Time_Of (1970, 1, 1);
            Before : constant Word_64 := Rose.Clock.Realtime;
            First  : constant Time := Clock;
            Second : constant Time := Clock;
            After  : constant Word_64 := Rose.Clock.Realtime;
            Read   : constant Word_64 := To_Word (First - Epoch);
         begin
            if Read + Tick < Before or else Read > After + Tick then
               Passed := False;
               Ada.Text_IO.Put (": Clock disagrees with Rose.Clock");
            end if;
            if Second < First then
               Passed := False;
               Ada.Text_IO.Put (": Clock went backwards");
            end if;
         end;
      end if;

      --  With a zone, local time is the zone's (#2157).

      if not Zone_Test then
         Passed := False;
      end if;

      return Passed;
   end Ada_Calendar_Test;

   -------------------
   -- Stand_In_Zone --
   -------------------

   procedure Stand_In_Zone
     (At_Time    : Word_64;
      Offset     : out Integer;
      Until_Time : out Word_64;
      Success    : out Boolean)
   is
   begin
      Zone_Calls := Zone_Calls + 1;
      if Zone_Fails then
         Offset := 0;
         Until_Time := 0;
         Success := False;
      elsif At_Time < Spring then
         Offset := 3_600;
         Until_Time := Spring;
         Success := True;
      elsif At_Time < Autumn then
         Offset := 7_200;
         Until_Time := Autumn;
         Success := True;
      else
         Offset := 3_600;
         Until_Time := Word_64'Last;
         Success := True;
      end if;
   end Stand_In_Zone;

   ---------------
   -- Zone_Test --
   ---------------

   function Zone_Test return Boolean is
      use Ada.Calendar;

      Given  : constant Rose.Zone_Source.Offset_Reader :=
                 Rose.Zone_Source.Source;
      Passed : Boolean := True;

      procedure Check
        (Year     : Year_Number;
         Month    : Month_Number;
         Day      : Day_Number;
         Seconds  : Day_Duration;
         Expected : Ada.Calendar.Time_Zones.Time_Offset;
         Message  : String);
      --  Check the offset, in minutes, at Seconds into Day in UTC.

      procedure Check_Calls (Expected : Natural; Message : String);

      -----------
      -- Check --
      -----------

      procedure Check
        (Year     : Year_Number;
         Month    : Month_Number;
         Day      : Day_Number;
         Seconds  : Day_Duration;
         Expected : Ada.Calendar.Time_Zones.Time_Offset;
         Message  : String)
      is
         At_Time : constant Time :=
                     Ada.Calendar.Formatting.Time_Of
                       (Year, Month, Day, Seconds, Time_Zone => 0);
      begin
         if Ada.Calendar.Time_Zones.UTC_Time_Offset (At_Time) /= Expected
         then
            Passed := False;
            Ada.Text_IO.Put (": " & Message);
         end if;
      end Check;

      -----------------
      -- Check_Calls --
      -----------------

      procedure Check_Calls (Expected : Natural; Message : String) is
      begin
         if Zone_Calls /= Expected then
            Passed := False;
            Ada.Text_IO.Put (": " & Message);
         end if;
      end Check_Calls;

   begin
      --  The run-time system asks the zone, on each side of each change.

      Rose.Zone_Source.Set (Stand_In_Zone'Access);
      Zone_Calls := 0;

      Check (2026, 1, 15, 43_200.0, 60, "winter");
      Check (2026, 3, 29, 3_599.0, 60, "before spring");
      Check (2026, 3, 29, 3_600.0, 120, "after spring");
      Check (2026, 7, 1, 0.0, 120, "summer");
      Check (2026, 10, 25, 3_599.0, 120, "before autumn");
      Check (2026, 10, 25, 3_600.0, 60, "after autumn");
      Check (2027, 1, 15, 0.0, 60, "next winter");

      --  Split gives the zone's local time.

      declare
         Y : Year_Number;
         M : Month_Number;
         D : Day_Number;
         S : Day_Duration;
      begin
         Split (Ada.Calendar.Formatting.Time_Of
                  (2026, 6, 30, 82_800.0, Time_Zone => 0),
                Y, M, D, S);
         if Y /= 2026 or else M /= 7 or else D /= 1 or else S /= 3_600.0
         then
            Passed := False;
            Ada.Text_IO.Put (": local split");
         end if;
      end;

      --  An answer is kept until the offset may change: a later time
      --  before the change doesn't ask again, an earlier one does.

      Rose.Zone_Source.Set (Stand_In_Zone'Access);
      Zone_Calls := 0;
      if Rose.Zone_Source.UTC_Offset (Spring + 10 * One_Second) /= 7_200
        or else Rose.Zone_Source.UTC_Offset (Autumn - One_Second) /= 7_200
      then
         Passed := False;
         Ada.Text_IO.Put (": kept offset");
      end if;
      Check_Calls (1, "asked again before the change");
      if Rose.Zone_Source.UTC_Offset (Spring) /= 7_200
        or else Rose.Zone_Source.UTC_Offset (Autumn) /= 3_600
      then
         Passed := False;
         Ada.Text_IO.Put (": offset at a change");
      end if;
      Check_Calls (3, "not asked outside the kept answer");

      --  A zone that fails gives UTC, and is asked again next time.

      Zone_Fails := True;
      Rose.Zone_Source.Set (Stand_In_Zone'Access);
      Zone_Calls := 0;
      Check (2026, 7, 1, 0.0, 0, "failing zone");
      Check (2026, 7, 1, 0.0, 0, "failing zone again");
      Check_Calls (2, "failure kept");
      Zone_Fails := False;
      Check (2026, 7, 1, 0.0, 120, "zone back");

      --  Without a zone, every time is UTC.

      Rose.Zone_Source.Set (null);
      Check (2026, 7, 1, 0.0, 0, "no zone");
      if Rose.Zone_Source.Has_Source then
         Passed := False;
         Ada.Text_IO.Put (": zone left");
      end if;

      Rose.Zone_Source.Set (Given);
      return Passed;
   end Zone_Test;

end Tests.Ada_Calendar;
