with Interfaces;

package Rose.Moments is

   --  Moments that people type, as a command's argument (ADR 0079,
   --  section 7; #2159). A moment is read in the zone that the caller
   --  gives, which is the command's own (Rose.Local_Zone), unless it says
   --  where it is: one that ends in Z is UTC, and one that ends in an
   --  offset, as +01:00, is at that offset from UTC.

   type Offset_Function is access function
     (At_Time : Interfaces.Integer_64)
      return Integer;
   --  A zone's offset from UTC, in seconds east of UTC, at the moment
   --  At_Time, in nanoseconds since 1970-01-01 00:00:00 UTC. Value asks
   --  for a moment after 2262, which At_Time can't hold, at its last.

   Moment_Error : exception;
   --  Raised by Value, with a message that says why.

   Forms : constant String :=
             "YYYY-MM-DD or YYYY-MM-DDTHH:MM[:SS], ending in Z for UTC,"
             & " or in +HH:MM or -HH:MM for an offset";
   --  The forms that Value reads, for a command's help.

   function Value
     (Text   : String;
      Offset : Offset_Function := null)
      return Interfaces.Unsigned_64;
   --  The moment Text, in nanoseconds since 1970-01-01 00:00:00 UTC. Text
   --  is a date, YYYY-MM-DD, for the start of that day, or a date and a
   --  time, YYYY-MM-DDTHH:MM or YYYY-MM-DDTHH:MM:SS. A date and a time
   --  can end in Z, for UTC, or in an offset from UTC, +HH:MM or -HH:MM;
   --  otherwise, as a date always, they are local time in Offset's zone,
   --  or in UTC if Offset is null.
   --
   --  A local time that the zone skips, as when daylight saving starts,
   --  or that it has twice, as when it ends, is read with the offset
   --  before the change: in Europe/Amsterdam, 02:30 on the day it starts
   --  is 01:30 UTC, and 02:30 on the day it ends is 00:30 UTC.
   --
   --  Raises Moment_Error if Text isn't a moment in one of those forms,
   --  or is before 1970-01-01 00:00:00 UTC, or after 2554-07-21, which a
   --  count of nanoseconds in 64 bits can't reach.

   function Local_To_UTC
     (Local  : Interfaces.Integer_64;
      Offset : Offset_Function)
      return Interfaces.Integer_64;
   --  The moment, in seconds since 1970-01-01 00:00:00 UTC, that is the
   --  local time Local in Offset's zone, where Local counts the seconds
   --  since 1970-01-01 00:00:00 of that zone's clock; Local itself if
   --  Offset is null. A local time that the zone skips, or has twice, is
   --  read with the offset before the change, as Value reads it. media
   --  reads a FAT stick's times with it (ADR 0079, section 7; #2160).

end Rose.Moments;
