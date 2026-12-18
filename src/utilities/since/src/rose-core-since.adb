with Rose.Command_Line;
with Rose.Interfaces.Core.Units;

procedure Rose.Core.Since
  (After  : String;
   Input  : in out Rose.Core.Since_Streams.T.Cursor;
   Output : in out Rose.Core.Since_Streams.T.Writer)
is
   package Units renames Rose.Interfaces.Core.Units;
   use type Units.Time;

   function Moment_Of (Text : String) return Units.Time;
   --  The moment Text, as YYYY-MM-DD or YYYY-MM-DDTHH:MM:SSZ in UTC, in
   --  nanoseconds since 1970-01-01T00:00:00Z. Raises Command_Failed if
   --  it isn't one.

   ---------------
   -- Moment_Of --
   ---------------

   function Moment_Of (Text : String) return Units.Time is

      function Number (First, Last : Positive) return Integer;
      --  The decimal number at Text (First .. Last), counted from 1, or
      --  -1 if it isn't one.

      function Days_From_Civil (Y, M, D : Natural) return Natural;
      --  Days since 1970-01-01 of the date Y-M-D, which isn't before it
      --  (Howard Hinnant's algorithm).

      procedure Refuse with No_Return;
      --  Text isn't a moment.

      ---------------------
      -- Days_From_Civil --
      ---------------------

      function Days_From_Civil (Y, M, D : Natural) return Natural is
         Year : constant Natural := (if M <= 2 then Y - 1 else Y);
         Era  : constant Natural := Year / 400;
         Yoe  : constant Natural := Year - Era * 400;
         Doy  : constant Natural :=
           (153 * (if M > 2 then M - 3 else M + 9) + 2) / 5 + D - 1;
         Doe  : constant Natural := Yoe * 365 + Yoe / 4 - Yoe / 100 + Doy;
      begin
         return Era * 146_097 + Doe - 719_468;
      end Days_From_Civil;

      ------------
      -- Number --
      ------------

      function Number (First, Last : Positive) return Integer is
         Result : Integer := 0;
      begin
         for Index in First .. Last loop
            declare
               Ch : constant Character := Text (Text'First + Index - 1);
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
         raise Rose.Command_Line.Command_Failed with
           "'" & Text & "' is not a moment in UTC from 1970 to 2554:"
           & " give YYYY-MM-DD or YYYY-MM-DDTHH:MM:SSZ";
      end Refuse;

      Month_Days : constant array (1 .. 12) of Positive :=
        (31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31);

   begin
      if (Text'Length /= 10 and then Text'Length /= 20)
        or else Text (Text'First + 4) /= '-'
        or else Text (Text'First + 7) /= '-'
        or else (Text'Length = 20
                 and then (Text (Text'First + 10) /= 'T'
                           or else Text (Text'First + 13) /= ':'
                           or else Text (Text'First + 16) /= ':'
                           or else Text (Text'First + 19) /= 'Z'))
      then
         Refuse;
      end if;

      declare
         Long   : constant Boolean := Text'Length = 20;
         Year   : constant Integer := Number (1, 4);
         Month  : constant Integer := Number (6, 7);
         Day    : constant Integer := Number (9, 10);
         Hour   : constant Integer := (if Long then Number (12, 13) else 0);
         Minute : constant Integer := (if Long then Number (15, 16) else 0);
         Second : constant Integer := (if Long then Number (18, 19) else 0);
         Leap   : constant Boolean :=
           Year mod 4 = 0 and then (Year mod 100 /= 0
                                    or else Year mod 400 = 0);
      begin
         if Year < 1970 or else Month not in 1 .. 12
           or else Day not in 1 .. Month_Days (Month)
           or else (Month = 2 and then Day = 29 and then not Leap)
           or else Hour not in 0 .. 23 or else Minute not in 0 .. 59
           or else Second not in 0 .. 59
         then
            Refuse;
         end if;

         declare
            Seconds : constant Units.Time :=
              Units.Time (Days_From_Civil (Year, Month, Day)) * 86_400
              + Units.Time (Hour * 3_600 + Minute * 60 + Second);
         begin

            --  Time counts nanoseconds in 64 bits, up to 2554-07-21:
            --  a later moment would wrap round to an earlier one.

            if Seconds > Units.Time'Last / 1_000_000_000 then
               Refuse;
            end if;
            return Seconds * 1_000_000_000;
         end;
      end;
   end Moment_Of;

   Least : constant Units.Time := Moment_Of (After);

begin
   while Input.Has_Element loop
      if Rose.Core.Since_Streams.To_Dated (Input).Moment > Least then
         Output.Put (Input.Element);
      end if;
      Input.Next;
   end loop;
end Rose.Core.Since;
