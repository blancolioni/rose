with Ada.Streams;

package Rose.Time_Zones is

   --  A reader of the tz database's compiled zone files, TZif (RFC 8536),
   --  version 2 or later, with no I/O: the caller gives it a file's bytes,
   --  and asks it for the offset from UTC at a moment (ADR 0079, section
   --  4). zones serves zones with it, and it is tested on the host.
   --
   --  A file has the zone's changes of offset, each a moment and the
   --  offset from then on, and a rule in the form of a POSIX TZ string,
   --  such as "CET-1CEST,M3.5.0,M10.5.0/3", for the moments after the
   --  last change. Files made "slim" by zic list only the changes that the
   --  rule doesn't give, so the rule is used for every moment after the
   --  last change in the list. Only the 64-bit data is read. Leap seconds
   --  are ignored, as Rose counts none (ADR 0020).

   Format_Error : exception;
   --  The bytes aren't a TZif file that this reader takes. The message
   --  says why.

   type Seconds is range -2 ** 63 .. 2 ** 63 - 1;
   --  A moment, in seconds since 1970-01-01 00:00:00 UTC, or a length of
   --  time, in seconds.

   Never : constant Seconds := Seconds'Last;
   --  What Offset_Until gives for a zone with no change after a moment.

   Max_Transitions   : constant := 4096;
   Max_Types         : constant := 256;
   Max_Abbreviations : constant := 1024;
   Max_Footer        : constant := 128;
   --  The most changes, local time types, bytes of abbreviations and
   --  characters of the rule that a file may have. A file with more is
   --  refused. The largest zone in tzdata 2026f has under 250 changes.

   type Zone (<>) is private;
   --  A zone's changes and rule.

   function Load (Data : Ada.Streams.Stream_Element_Array) return Zone;
   --  The zone in Data, a TZif file of version 2 or later.
   --
   --  Raises Format_Error if Data doesn't start with "TZif", if its
   --  version is 1, if a count is more than this reader takes, if Data
   --  ends early, if a change isn't later than the one before it, if a
   --  change's type or a type's abbreviation is out of range, or if the
   --  rule can't be read.

   function UTC_Offset
     (Item    : Zone;
      At_Time : Seconds)
      return Integer;
   --  Seconds to add to UTC for the local time in Item at At_Time.

   function Offset_Until
     (Item    : Zone;
      At_Time : Seconds)
      return Seconds;
   --  The first moment after At_Time at which the offset from UTC isn't
   --  the offset at At_Time, or Never. A change of abbreviation or of
   --  daylight saving alone, with the same offset, isn't counted.

   function Abbreviation
     (Item    : Zone;
      At_Time : Seconds)
      return String;
   --  The abbreviation of the local time in Item at At_Time, such as
   --  "CET", or "+0530" where the database has none.

   function Rule (Item : Zone) return String;
   --  Item's rule, the TZ string, or "" if the file has none.

private

   type Offset_Seconds is range -25 * 3600 .. 26 * 3600;
   --  An offset from UTC. RFC 8536 allows any 32-bit offset but -2 ** 31;
   --  the database's are within a day.

   type Rule_Kind is (Julian_No_Leap, Zero_Based_Day, Month_Week_Day);
   --  Jn, n and Mm.w.d: day n of the year from 1 to 365, February 29
   --  never counted; day n from 0 to 365, February 29 counted in a leap
   --  year; and day d of the week (0 is Sunday) in week w (5 is the last)
   --  of month m.

   type Change_Rule is
      record
         Kind  : Rule_Kind := Month_Week_Day;
         Day   : Natural := 0;
         Week  : Natural := 0;
         Month : Natural := 0;
         Time  : Integer := 7200;
         --  Seconds after midnight, local time, which may be negative or
         --  past 24 hours (RFC 8536, section 3.3.1).
      end record;

   type Abbreviation_Range is
      record
         First, Last : Natural := 0;
      end record;
   --  A name in the rule's text, Rule_Text (First .. Last).

   type Rule_Record is
      record
         Present  : Boolean := False;
         Has_DST  : Boolean := False;
         Std      : Offset_Seconds := 0;
         DST      : Offset_Seconds := 0;
         --  East of UTC, unlike a TZ string's offsets.
         Std_Name : Abbreviation_Range;
         DST_Name : Abbreviation_Range;
         Start    : Change_Rule;
         --  When daylight saving starts, in standard time.
         Finish   : Change_Rule;
         --  When it ends, in daylight saving time.
      end record;

   type Local_Time_Type is
      record
         Offset     : Offset_Seconds := 0;
         Is_DST     : Boolean := False;
         Abbr_Index : Natural := 0;
      end record;

   type Transition_Times is array (Positive range <>) of Seconds;
   type Transition_Types is array (Positive range <>) of Natural;
   type Type_Array is array (Natural range <>) of Local_Time_Type;

   type Zone
     (Transition_Count   : Natural;
      Last_Type          : Natural;
      Abbreviation_Count : Natural;
      Rule_Length        : Natural)
   is
      record
         Times       : Transition_Times (1 .. Transition_Count);
         Types       : Transition_Types (1 .. Transition_Count);
         Local_Types : Type_Array (0 .. Last_Type);
         Names       : String (1 .. Abbreviation_Count);
         Rule_Text   : String (1 .. Rule_Length);
         Footer      : Rule_Record;
      end record;

end Rose.Time_Zones;
