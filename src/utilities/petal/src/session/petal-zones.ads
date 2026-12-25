with Rose.Capabilities;

package Petal.Zones is

   --  The session's time zone (ADR 0079, sections 3 and 5; #2158). The
   --  user's zone is their rose-core setting settings/time-zone, in
   --  home/package-state/rose-core (ADR 0042, section 7): a zone name,
   --  such as Europe/Amsterdam. Petal gives the zone to each command
   --  with the Time.Zone_Service role, and the zones process's
   --  Time.Zones to each command with the Time.Zones_Service role.

   procedure Set_Zones (Zones : Rose.Capabilities.Capability);
   --  Zones is the zones process's Time.Zones, from petal's
   --  Time.Zones_Service role, or null if there is none.

   function Zones return Rose.Capabilities.Capability;
   --  The Time.Zones that Set_Zones gave, or null.

   function Session_Zone return Rose.Capabilities.Capability;
   --  The Time.Zone that the user's setting names now, which petal keeps
   --  until the setting changes.
   --  The setting is read at each call, so a command launched after it
   --  changes gets the new zone, and one that is already running keeps
   --  the zone it was given. If the setting is missing, it is the
   --  system's zone (Time.Zones.System_Zone), asked for at each call, so
   --  that a change to the system's zone reaches the session too (#2161).
   --  If the setting names no zone, it is the system's zone too, and
   --  petal says so once for each name. It is
   --  the null cap if there is no Time.Zones, or it can't be reached.

end Petal.Zones;
