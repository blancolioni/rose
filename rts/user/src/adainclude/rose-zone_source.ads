with Rose.Words;

package Rose.Zone_Source is
   pragma Preelaborate;

   --  Where the run-time system gets the local time's offset from UTC
   --  (#2157, ADR 0079 section 6). It can't reach a zone itself: a
   --  program has a cap for one from its Time.Zone_Service role, and
   --  Rose.Local_Zone.Open registers a reader of it here. With no reader,
   --  local time is UTC.
   --
   --  This body is Ada.Calendar's __gnat_localtime_tzoff, so that
   --  Ada.Calendar.Time_Zones.UTC_Time_Offset, Formatting and Split give
   --  the zone's local time.

   type Offset_Reader is access procedure
     (At_Time    : Rose.Words.Word_64;
      Offset     : out Integer;
      Until_Time : out Rose.Words.Word_64;
      Success    : out Boolean);
   --  Set Offset to the zone's offset from UTC at At_Time, in seconds east
   --  of UTC, and Until_Time to the first moment after At_Time at which it
   --  may change. Times are in nanoseconds since 1970-01-01 00:00:00 UTC.
   --  Success is False if the zone couldn't be asked.

   procedure Set (Source : Offset_Reader);
   --  Use Source for UTC_Offset. Null removes the source, so local time is
   --  UTC again. Either forgets the cached offset.

   function Has_Source return Boolean;

   function Source return Offset_Reader;
   --  The source that Set gave, or null.

   function UTC_Offset (At_Time : Rose.Words.Word_64) return Integer;
   --  The offset from UTC at At_Time, in seconds east of UTC. It is 0
   --  with no source, and when the source fails, which is asked again
   --  next time. Otherwise the answer is kept until its Until_Time, so a
   --  conversion asks the zone once each time the offset may change.

end Rose.Zone_Source;
