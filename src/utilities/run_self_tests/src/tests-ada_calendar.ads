package Tests.Ada_Calendar is

   function Ada_Calendar_Test return Boolean;
   --  Ada.Calendar from the run-time system (#497): dates and back,
   --  including leap days, the time zone, Formatting, and a Clock that
   --  agrees with Rose.Clock and doesn't go backwards. It runs after
   --  Tests.Clock.Clock_Test, which opens the clock. Local time is UTC
   --  without a zone, and a stand-in zone's with one: the offset on each
   --  side of a change, kept until the next, and UTC when the zone fails
   --  (#2157).

end Tests.Ada_Calendar;
