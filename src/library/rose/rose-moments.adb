package body Rose.Moments is

   use Interfaces;

   Nanoseconds : constant := 1_000_000_000;
   Day_Seconds : constant := 86_400;

   Last_Seconds : constant Integer_64 :=
                    Integer_64 (Unsigned_64'Last / Nanoseconds);
   --  The last second that a count of nanoseconds in 64 bits reaches, in
   --  2554.

   -----------
   -- Value --
   -----------

   function Value
     (Text   : String;
      Offset : Offset_Function := null)
      return Interfaces.Unsigned_64
   is

      function Number (First, Last : Positive) return Integer;
      --  The decimal number at Text (First .. Last), counted from 1, or
      --  -1 if it isn't one.

      function At_Character (Index : Positive) return Character
      is (Text (Text'First + Index - 1));
      --  The character at Index, counted from 1.

      function Days_From_Civil (Y, M, D : Integer) return Integer_64;
      --  Days since 1970-01-01 of the date Y-M-D, which isn't before it
      --  (Howard Hinnant's algorithm).

      function Zone_Offset (Seconds : Integer_64) return Integer_64;
      --  Offset's offset, in seconds, at Seconds since 1970 UTC.

      function Local_To_UTC (Local : Integer_64) return Integer_64;
      --  The moment, in seconds since 1970 UTC, that is the local time
      --  Local, counted in seconds as if it were UTC, in Offset's zone.

      procedure Refuse with No_Return;
      --  Text isn't a moment.

      ---------------------
      -- Days_From_Civil --
      ---------------------

      function Days_From_Civil (Y, M, D : Integer) return Integer_64 is
         Year : constant Integer_64 :=
                  Integer_64 (if M <= 2 then Y - 1 else Y);
         Era  : constant Integer_64 := Year / 400;
         Yoe  : constant Integer_64 := Year - Era * 400;
         Doy  : constant Integer_64 :=
                  Integer_64 ((153 * (if M > 2 then M - 3 else M + 9) + 2)
                              / 5 + D - 1);
         Doe  : constant Integer_64 :=
                  Yoe * 365 + Yoe / 4 - Yoe / 100 + Doy;
      begin
         return Era * 146_097 + Doe - 719_468;
      end Days_From_Civil;

      ------------------
      -- Local_To_UTC --
      ------------------

      function Local_To_UTC (Local : Integer_64) return Integer_64 is
         Before : constant Integer_64 := Zone_Offset (Local - Day_Seconds);
         After  : constant Integer_64 := Zone_Offset (Local + Day_Seconds);
      begin
         --  A zone changes its offset at most once in two days, so the
         --  offsets a day either side are the only ones Local can have.
         --  If both read it as a moment that has that offset, Local is
         --  in an overlap; if neither, in a gap: either way, the offset
         --  before the change is used.

         if Before = After then
            return Local - Before;
         elsif Zone_Offset (Local - Before) = Before then
            return Local - Before;
         elsif Zone_Offset (Local - After) = After then
            return Local - After;
         else
            return Local - Before;
         end if;
      end Local_To_UTC;

      ------------
      -- Number --
      ------------

      function Number (First, Last : Positive) return Integer is
         Result : Integer := 0;
      begin
         for Index in First .. Last loop
            declare
               Ch : constant Character := At_Character (Index);
            begin
               if Ch not in '0' .. '9' then
                  return -1;
               end if;
               Result := Result * 10
                 + Character'Pos (Ch) - Character'Pos ('0');
            end;
         end loop;
         return Result;
      end Number;

      ------------
      -- Refuse --
      ------------

      procedure Refuse is
      begin
         raise Moment_Error with
           "'" & Text & "' is not a moment from 1970 to 2554: give "
           & Forms;
      end Refuse;

      -----------------
      -- Zone_Offset --
      -----------------

      function Zone_Offset (Seconds : Integer_64) return Integer_64 is
         Last : constant Integer_64 := Integer_64'Last / Nanoseconds;
      begin
         if Offset = null then
            return 0;
         elsif Seconds <= 0 then
            return Integer_64 (Offset (0));
         elsif Seconds >= Last then
            return Integer_64 (Offset (Integer_64'Last));
         else
            return Integer_64 (Offset (Seconds * Nanoseconds));
         end if;
      end Zone_Offset;

      Month_Days : constant array (1 .. 12) of Positive :=
        (31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31);

      Length : constant Natural := Text'Length;

      Has_Time    : Boolean := False;
      Has_Seconds : Boolean := False;
      Zone_At     : Natural := 0;
      --  Where Z or the offset starts, counted from 1, or 0 if there is
      --  none.

      Year, Month, Day         : Integer;
      Hour, Minute, Second     : Integer := 0;
      Given_Offset             : Integer_64 := 0;
      Is_Local                 : Boolean := True;
      Local                    : Integer_64;
      Result                   : Integer_64;

   begin
      if Length < 10
        or else At_Character (5) /= '-'
        or else At_Character (8) /= '-'
      then
         Refuse;
      end if;

      if Length > 10 then
         if Length < 16
           or else At_Character (11) /= 'T'
           or else At_Character (14) /= ':'
         then
            Refuse;
         end if;
         Has_Time := True;
         Has_Seconds := Length >= 19 and then At_Character (17) = ':';
         Zone_At := (if Has_Seconds then 20 else 17);
         if Zone_At > Length then
            Zone_At := 0;
         end if;
      end if;

      if Zone_At > 0 then
         if At_Character (Zone_At) = 'Z' and then Zone_At = Length then
            Is_Local := False;
         elsif At_Character (Zone_At) in '+' | '-'
           and then Zone_At + 5 = Length
           and then At_Character (Zone_At + 3) = ':'
         then
            declare
               Hours   : constant Integer :=
                           Number (Zone_At + 1, Zone_At + 2);
               Minutes : constant Integer :=
                           Number (Zone_At + 4, Zone_At + 5);
            begin
               if Hours not in 0 .. 23 or else Minutes not in 0 .. 59 then
                  Refuse;
               end if;
               Given_Offset := Integer_64 (Hours * 3_600 + Minutes * 60);
               if At_Character (Zone_At) = '-' then
                  Given_Offset := -Given_Offset;
               end if;
               Is_Local := False;
            end;
         else
            Refuse;
         end if;
      elsif Has_Time and then Length /= (if Has_Seconds then 19 else 16)
      then
         Refuse;
      end if;

      Year := Number (1, 4);
      Month := Number (6, 7);
      Day := Number (9, 10);
      if Has_Time then
         Hour := Number (12, 13);
         Minute := Number (15, 16);
         if Has_Seconds then
            Second := Number (18, 19);
         end if;
      end if;

      if Year not in 1970 .. 2554 or else Month not in 1 .. 12
        or else Day not in 1 .. Month_Days (Month)
        or else (Month = 2 and then Day = 29
                 and then not (Year mod 4 = 0
                               and then (Year mod 100 /= 0
                                         or else Year mod 400 = 0)))
        or else Hour not in 0 .. 23 or else Minute not in 0 .. 59
        or else Second not in 0 .. 59
      then
         Refuse;
      end if;

      Local := Days_From_Civil (Year, Month, Day) * Day_Seconds
        + Integer_64 (Hour * 3_600 + Minute * 60 + Second);

      Result := (if Is_Local then Local_To_UTC (Local)
                 else Local - Given_Offset);

      if Result < 0 or else Result > Last_Seconds then
         Refuse;
      end if;
      return Unsigned_64 (Result) * Nanoseconds;
   end Value;

end Rose.Moments;
