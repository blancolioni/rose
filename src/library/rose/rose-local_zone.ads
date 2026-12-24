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

end Rose.Local_Zone;
