with Ada.Command_Line;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces;

with Rose.Moments;
with Rose.Time_Zones;

procedure Test_Time_Zones is

   --  The tests of Rose.Time_Zones (ADR 0079, section 4; #2156), on the
   --  zone files that the build makes: "make test-time-zones" unpacks
   --  //library/time-zones.zip and runs
   --
   --     ./build/test_time_zones DIRECTORY
   --
   --  The moments were worked out with Python's datetime, in UTC.
   --
   --  It tests Rose.Moments too (ADR 0079, section 7; #2159), reading
   --  local times with the offsets of these zones.

   use Rose.Time_Zones;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   Directory : constant String :=
     (if Ada.Command_Line.Argument_Count = 1
      then Ada.Command_Line.Argument (1)
      else "build/zones");

   Jan_15_2026   : constant Seconds := 1_768_435_200;
   Jul_1_2026    : constant Seconds := 1_782_864_000;
   Jul_1_1990    : constant Seconds := 646_790_400;
   Jul_1_2038    : constant Seconds := 2_161_555_200;
   Jan_15_2040   : constant Seconds := 2_210_198_400;
   Jan_15_2100   : constant Seconds := 4_103_654_400;
   Jul_1_2100    : constant Seconds := 4_118_083_200;

   function Read_Zone (Name : String) return Zone;
   --  The zone file Name, under Directory.

   procedure Check
     (Label    : String;
      Got      : Seconds;
      Expected : Seconds);

   procedure Check
     (Label    : String;
      Got      : String;
      Expected : String);

   procedure Check_Offset
     (Item     : Zone;
      Name     : String;
      At_Time  : Seconds;
      Expected : Integer;
      Abbr     : String);
   --  Item's offset at At_Time is Expected, and its abbreviation Abbr.

   procedure Check_Until
     (Item     : Zone;
      Name     : String;
      At_Time  : Seconds;
      Expected : Seconds);
   --  Item's next change after At_Time is at Expected, and the offset
   --  there isn't the offset just before it.

   procedure Check_Bad (Label : String; Data : String);
   --  Load raises Format_Error for Data.

   type Zone_Access is access constant Zone;

   Current : Zone_Access;
   --  The zone that Current_Offset gives the offsets of, or none for UTC.

   function Current_Offset (At_Time : Interfaces.Integer_64) return Integer;
   --  A Rose.Moments.Offset_Function for Current.

   procedure Check_Moment (Text : String; Expected : Seconds);
   --  Rose.Moments.Value reads Text, in Current, as Expected.

   procedure Check_Local
     (Label    : String;
      Local    : Seconds;
      Expected : Seconds);
   --  Rose.Moments.Local_To_UTC reads Local, in Current, as Expected.

   procedure Check_Refused (Text : String);
   --  Rose.Moments.Value raises Moment_Error for Text.

   -----------
   -- Check --
   -----------

   procedure Check
     (Label    : String;
      Got      : Seconds;
      Expected : Seconds)
   is
   begin
      Checks := Checks + 1;
      if Got /= Expected then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line
           ("FAIL " & Label & ": got" & Seconds'Image (Got)
            & ", expected" & Seconds'Image (Expected));
      end if;
   end Check;

   procedure Check
     (Label    : String;
      Got      : String;
      Expected : String)
   is
   begin
      Checks := Checks + 1;
      if Got /= Expected then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line
           ("FAIL " & Label & ": got """ & Got & """, expected """
            & Expected & """");
      end if;
   end Check;

   ---------------
   -- Check_Bad --
   ---------------

   procedure Check_Bad (Label : String; Data : String) is
      Bytes : Ada.Streams.Stream_Element_Array
        (1 .. Ada.Streams.Stream_Element_Offset (Data'Length));
   begin
      for I in Bytes'Range loop
         Bytes (I) := Character'Pos
           (Data (Data'First + Natural (I) - 1));
      end loop;
      Checks := Checks + 1;
      declare
         Item : constant Zone := Load (Bytes);
      begin
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line
           ("FAIL " & Label & ": loaded, with rule """ & Rule (Item)
            & """");
      end;
   exception
      when Format_Error =>
         null;
   end Check_Bad;

   -----------------
   -- Check_Local --
   -----------------

   procedure Check_Local
     (Label    : String;
      Local    : Seconds;
      Expected : Seconds)
   is
      Offset : constant Rose.Moments.Offset_Function :=
                 (if Current = null then null
                  else Current_Offset'Unrestricted_Access);
   begin
      Check
        (Label,
         Seconds
           (Rose.Moments.Local_To_UTC
              (Interfaces.Integer_64 (Local), Offset)),
         Expected);
   end Check_Local;

   ------------------
   -- Check_Moment --
   ------------------

   procedure Check_Moment (Text : String; Expected : Seconds) is
      use type Interfaces.Unsigned_64;
      Label : constant String := "moment " & Text;
   begin
      Checks := Checks + 1;
      declare
         Got : constant Interfaces.Unsigned_64 :=
           Rose.Moments.Value (Text, Current_Offset'Unrestricted_Access);
      begin
         if Got /= Interfaces.Unsigned_64 (Expected) * 1_000_000_000 then
            Ada.Text_IO.Put_Line
              ("FAIL " & Label & ": got"
               & Interfaces.Unsigned_64'Image (Got / 1_000_000_000)
               & ", expected" & Seconds'Image (Expected));
            Failures := Failures + 1;
         end if;
      end;
   exception
      when Rose.Moments.Moment_Error =>
         Ada.Text_IO.Put_Line ("FAIL " & Label & ": refused");
         Failures := Failures + 1;
   end Check_Moment;

   ------------------
   -- Check_Offset --
   ------------------

   procedure Check_Offset
     (Item     : Zone;
      Name     : String;
      At_Time  : Seconds;
      Expected : Integer;
      Abbr     : String)
   is
      Label : constant String := Name & " at" & Seconds'Image (At_Time);
   begin
      Check (Label & " offset",
             Seconds (UTC_Offset (Item, At_Time)), Seconds (Expected));
      Check (Label & " abbreviation", Abbreviation (Item, At_Time), Abbr);
   end Check_Offset;

   -------------------
   -- Check_Refused --
   -------------------

   procedure Check_Refused (Text : String) is
      Got : Interfaces.Unsigned_64;
   begin
      Checks := Checks + 1;
      Got := Rose.Moments.Value (Text, Current_Offset'Unrestricted_Access);
      Ada.Text_IO.Put_Line
        ("FAIL refused " & Text & ": read as"
         & Interfaces.Unsigned_64'Image (Got));
      Failures := Failures + 1;
   exception
      when Rose.Moments.Moment_Error =>
         null;
   end Check_Refused;

   -----------------
   -- Check_Until --
   -----------------

   procedure Check_Until
     (Item     : Zone;
      Name     : String;
      At_Time  : Seconds;
      Expected : Seconds)
   is
      Label : constant String :=
        Name & " until, from" & Seconds'Image (At_Time);
      Got   : constant Seconds := Offset_Until (Item, At_Time);
   begin
      Check (Label, Got, Expected);
      if Got = Expected and then Expected /= Never then
         Checks := Checks + 1;
         if UTC_Offset (Item, Expected - 1) = UTC_Offset (Item, Expected)
           or else UTC_Offset (Item, Expected - 1)
                   /= UTC_Offset (Item, At_Time)
         then
            Failures := Failures + 1;
            Ada.Text_IO.Put_Line
              ("FAIL " & Label & ": the offset doesn't change there");
         end if;
      end if;
   end Check_Until;

   --------------------
   -- Current_Offset --
   --------------------

   function Current_Offset (At_Time : Interfaces.Integer_64) return Integer
   is
      use type Interfaces.Integer_64;
   begin
      if Current = null then
         return 0;
      end if;
      return UTC_Offset (Current.all, Seconds (At_Time / 1_000_000_000));
   end Current_Offset;

   ---------------
   -- Read_Zone --
   ---------------

   function Read_Zone (Name : String) return Zone is
      Path : constant String := Directory & "/" & Name;
      Size : constant Ada.Streams.Stream_Element_Offset :=
        Ada.Streams.Stream_Element_Offset (Ada.Directories.Size (Path));
      File : Ada.Streams.Stream_IO.File_Type;
      Data : Ada.Streams.Stream_Element_Array (1 .. Size);
      Last : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Path);
      Ada.Streams.Stream_IO.Read (File, Data, Last);
      Ada.Streams.Stream_IO.Close (File);
      return Load (Data (1 .. Last));
   end Read_Zone;

begin

   declare
      UTC : constant Zone := Read_Zone ("UTC");
   begin
      Check ("UTC rule", Rule (UTC), "UTC0");
      Check_Offset (UTC, "UTC", 0, 0, "UTC");
      Check_Offset (UTC, "UTC", Jul_1_2026, 0, "UTC");
      Check_Until (UTC, "UTC", Jan_15_2026, Never);
   end;

   declare
      Amsterdam : constant Zone := Read_Zone ("Europe/Amsterdam");
      Name      : constant String := "Europe/Amsterdam";
   begin
      Check ("Amsterdam rule", Rule (Amsterdam), "CET-1CEST,M3.5.0,M10.5.0/3");
      Check_Offset (Amsterdam, Name, Jan_15_2026, 3600, "CET");
      Check_Offset (Amsterdam, Name, Jul_1_2026, 7200, "CEST");
      Check_Offset (Amsterdam, Name, Jul_1_1990, 7200, "CEST");
      Check_Offset (Amsterdam, Name, Jul_1_2100, 7200, "CEST");

      --  Daylight saving starts on 2026-03-29 at 01:00 UTC, and ends on
      --  2026-10-25 at 01:00 UTC.

      Check_Offset (Amsterdam, Name, 1_774_746_000 - 1, 3600, "CET");
      Check_Offset (Amsterdam, Name, 1_774_746_000, 7200, "CEST");
      Check_Offset (Amsterdam, Name, 1_792_890_000 - 1, 7200, "CEST");
      Check_Offset (Amsterdam, Name, 1_792_890_000, 3600, "CET");
      Check_Until (Amsterdam, Name, Jan_15_2026, 1_774_746_000);
      Check_Until (Amsterdam, Name, 1_774_746_000, 1_792_890_000);
      Check_Until (Amsterdam, Name, Jan_15_2040, 2_216_250_000);
      Check_Until (Amsterdam, Name, Jan_15_2100, 4_109_878_800);
   end;

   declare
      New_York : constant Zone := Read_Zone ("America/New_York");
      Name     : constant String := "America/New_York";
   begin
      Check_Offset (New_York, Name, Jan_15_2026, -18_000, "EST");
      Check_Offset (New_York, Name, Jul_1_2026, -14_400, "EDT");
      Check_Offset (New_York, Name, Jul_1_2038, -14_400, "EDT");

      --  2026-03-08 at 07:00 UTC, and 2026-11-01 at 06:00 UTC.

      Check_Until (New_York, Name, Jan_15_2026, 1_772_953_200);
      Check_Until (New_York, Name, Jul_1_2026, 1_793_512_800);
      Check_Offset (New_York, Name, 1_793_512_800, -18_000, "EST");
   end;

   declare
      Lord_Howe : constant Zone := Read_Zone ("Australia/Lord_Howe");
      Name      : constant String := "Australia/Lord_Howe";
   begin

      --  Half an hour of daylight saving, in the southern summer: it ends
      --  on 2026-04-04 at 15:00 UTC, and starts again on 2026-10-03 at
      --  15:30 UTC.

      Check_Offset (Lord_Howe, Name, Jan_15_2026, 39_600, "+11");
      Check_Offset (Lord_Howe, Name, Jul_1_2026, 37_800, "+1030");
      Check_Until (Lord_Howe, Name, Jan_15_2026, 1_775_314_800);
      Check_Until (Lord_Howe, Name, Jul_1_2026, 1_791_041_400);
      Check_Offset (Lord_Howe, Name, 1_791_041_400, 39_600, "+11");
   end;

   declare
      Dublin : constant Zone := Read_Zone ("Europe/Dublin");
      Name   : constant String := "Europe/Dublin";
   begin

      --  Ireland's standard time is summer time, and its winter time is
      --  the "daylight saving" of the rule, an hour back.

      Check_Offset (Dublin, Name, Jan_15_2026, 0, "GMT");
      Check_Offset (Dublin, Name, Jul_1_2026, 3600, "IST");
      Check_Offset (Dublin, Name, Jan_15_2100, 0, "GMT");
      Check_Until (Dublin, Name, Jan_15_2026, 1_774_746_000);
   end;

   declare
      Kolkata : constant Zone := Read_Zone ("Asia/Kolkata");
   begin
      Check_Offset (Kolkata, "Asia/Kolkata", Jul_1_2026, 19_800, "IST");
      Check_Until (Kolkata, "Asia/Kolkata", Jul_1_1990, Never);
   end;

   declare
      Eastern : constant Zone := Read_Zone ("US/Eastern");
   begin
      Check_Offset (Eastern, "US/Eastern", Jul_1_2026, -14_400, "EDT");
   end;

   --  Moments that people type (#2159). Without a zone, a local time is
   --  UTC.

   Current := null;
   Check_Moment ("2026-07-01", Jul_1_2026);
   Check_Moment ("2026-07-01T00:00", Jul_1_2026);
   Check_Moment ("2026-07-01T00:00:00Z", Jul_1_2026);
   Check_Moment ("2026-07-01T00:00:00+05:30", 1_782_844_200);
   Check_Moment ("2026-07-01T00:00-05:00", 1_782_882_000);
   Check_Moment ("2554-07-21T23:34:33Z", 18_446_744_073);
   Check_Refused ("2554-07-21T23:34:34Z");
   Check_Refused ("yesterday");
   Check_Refused ("2999-01-01");
   Check_Refused ("1969-12-31T23:00:00Z");
   Check_Refused ("2026-02-29");
   Check_Refused ("2026-07-01T24:00");
   Check_Refused ("2026-07-01T12:60");
   Check_Refused ("2026-07-01Z");
   Check_Refused ("2026-07-01T12");
   Check_Refused ("2026-07-01T12:00+5");
   Check_Refused ("2026-07-01T12:00:00+01:00x");
   Check_Refused ("2026-07-01 12:00");

   --  In Amsterdam: a local time is read with the offset it has then, a
   --  time in the gap when daylight saving starts, and one in the hour
   --  that is there twice when it ends, with the offset before.

   Current := new Zone'(Read_Zone ("Europe/Amsterdam"));
   Check_Moment ("2026-01-15", 1_768_431_600);
   Check_Moment ("2026-07-01T00:00", 1_782_856_800);
   Check_Moment ("2026-07-01T00:00:30", 1_782_856_830);
   Check_Moment ("2026-07-01T00:00:00Z", Jul_1_2026);
   Check_Moment ("2026-03-29T01:59:59", 1_774_745_999);
   Check_Moment ("2026-03-29T02:30", 1_774_747_800);
   Check_Moment ("2026-03-29T03:00", 1_774_746_000);
   Check_Moment ("2026-10-25T02:30", 1_792_888_200);
   Check_Moment ("2026-10-25T03:30", 1_792_895_400);
   Check_Refused ("1970-01-01");

   --  A FAT stick's times, which media reads in the system's zone
   --  (#2160): in Amsterdam, noon in July is 10:00 UTC and noon in
   --  January 11:00 UTC, and 02:30 on the day that daylight saving starts
   --  is read with the offset before. Without a zone, a local time is
   --  UTC.

   Check_Local ("FAT noon in July", Jul_1_2026 + 43_200, Jul_1_2026 + 36_000);
   Check_Local
     ("FAT noon in January", Jan_15_2026 + 43_200, Jan_15_2026 + 39_600);
   Check_Local ("FAT in the gap", 1_774_751_400, 1_774_747_800);
   Current := null;
   Check_Local
     ("FAT without a zone", Jul_1_2026 + 43_200, Jul_1_2026 + 43_200);

   --  In New York, the moment that the boot test types.

   Current := new Zone'(Read_Zone ("America/New_York"));
   Check_Moment ("2025-12-31T18:59:59", 1_767_225_599);
   Check_Moment ("2025-12-31T18:59:59-05:00", 1_767_225_599);
   Check_Moment ("2025-12-31T23:59:59Z", 1_767_225_599);

   Check_Bad ("empty", "");
   Check_Bad ("not TZif", "TZXf2" & (1 .. 60 => ASCII.NUL));
   Check_Bad ("version 1", "TZif" & ASCII.NUL & (1 .. 60 => ASCII.NUL));
   Check_Bad ("short", "TZif2" & (1 .. 30 => ASCII.NUL));

   Ada.Text_IO.Put_Line
     ("time zones:" & Natural'Image (Checks) & " checks,"
      & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Time_Zones;
