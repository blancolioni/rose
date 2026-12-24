with Interfaces;

with Rose.Capabilities;

package Rose.Local_Zone is

   --  The program's time zone (ADR 0079, section 6), through a cap to the
   --  Time.Zone interface. A program gets the cap from its
   --  Time.Zone_Service role, and Rose.Command_Line.Launch opens it before
   --  the program's main runs, so that Ada.Calendar gives the zone's local
   --  time (#2157). Without one, local time is UTC.

   procedure Open (Zone : Rose.Capabilities.Capability);
   --  Use Zone, a cap for the Time.Zone interface, for Ada.Calendar's
   --  local time, through Rose.Zone_Source.

   function Is_Open return Boolean;

   function Name return String
     with Pre => Is_Open;
   --  The zone's name, such as Europe/Amsterdam, or "" if it can't be
   --  reached.

   function Offset
     (At_Time : Standard.Interfaces.Integer_64)
      return Integer;
   --  The offset from UTC, in seconds east of UTC, of the program's local
   --  time at At_Time, in nanoseconds since 1970-01-01 00:00:00 UTC, as
   --  Ada.Calendar has it (Rose.Zone_Source): 0 without a zone. A moment
   --  before 1970 has the offset of 1970. It is a Rose.Moments
   --  Offset_Function, for reading and showing moments (#2159).

end Rose.Local_Zone;
