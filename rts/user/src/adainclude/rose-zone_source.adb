with Interfaces.C;

package body Rose.Zone_Source is

   use Rose.Words;

   Nanoseconds : constant := 1_000_000_000;

   The_Source : Offset_Reader := null;

   --  The last answer, which holds from Cached_From up to, and not
   --  including, Cached_Until. Cached_From = Cached_Until means none.

   Cached_From   : Word_64 := 0;
   Cached_Until  : Word_64 := 0;
   Cached_Offset : Integer := 0;

   procedure Localtime_Tzoff
     (Timer       : not null access constant Long_Long_Integer;
      Is_Historic : not null access constant Integer;
      Off         : not null access Standard.Interfaces.C.long)
     with Export, Convention => C,
          External_Name => "__gnat_localtime_tzoff";
   --  Ada.Calendar's question (a-calend.adb): the offset, in seconds east
   --  of UTC, at Timer, in seconds since 1970-01-01 00:00:00 UTC. Rose's
   --  OS_Time is a Long_Long_Integer (s-os_lib.ads). Is_Historic is for
   --  Windows, which only knows today's rules: a zone here knows them all.

   ----------------
   -- Has_Source --
   ----------------

   function Has_Source return Boolean is
   begin
      return The_Source /= null;
   end Has_Source;

   ---------------------
   -- Localtime_Tzoff --
   ---------------------

   procedure Localtime_Tzoff
     (Timer       : not null access constant Long_Long_Integer;
      Is_Historic : not null access constant Integer;
      Off         : not null access Standard.Interfaces.C.long)
   is
      pragma Unreferenced (Is_Historic);
      Last_Second : constant Long_Long_Integer :=
                      Long_Long_Integer (Word_64'Last / Nanoseconds);
      At_Time     : Word_64;
   begin
      --  Zones start in 1970 (Core.Units.Time), so a time before it has
      --  the offset of the first moment there is.

      if Timer.all <= 0 then
         At_Time := 0;
      elsif Timer.all >= Last_Second then
         At_Time := Word_64 (Last_Second) * Nanoseconds;
      else
         At_Time := Word_64 (Timer.all) * Nanoseconds;
      end if;
      Off.all := Standard.Interfaces.C.long (UTC_Offset (At_Time));
   end Localtime_Tzoff;

   ---------
   -- Set --
   ---------

   procedure Set (Source : Offset_Reader) is
   begin
      The_Source := Source;
      Cached_From := 0;
      Cached_Until := 0;
      Cached_Offset := 0;
   end Set;

   ------------
   -- Source --
   ------------

   function Source return Offset_Reader is
   begin
      return The_Source;
   end Source;

   ----------------
   -- UTC_Offset --
   ----------------

   function UTC_Offset (At_Time : Rose.Words.Word_64) return Integer is
      Offset     : Integer;
      Until_Time : Word_64;
      Success    : Boolean;
   begin
      if The_Source = null then
         return 0;
      end if;

      if At_Time >= Cached_From and then At_Time < Cached_Until then
         return Cached_Offset;
      end if;

      The_Source.all (At_Time, Offset, Until_Time, Success);
      if not Success then
         return 0;
      end if;

      Cached_From := At_Time;
      Cached_Until := Until_Time;
      Cached_Offset := Offset;
      return Offset;
   end UTC_Offset;

end Rose.Zone_Source;
