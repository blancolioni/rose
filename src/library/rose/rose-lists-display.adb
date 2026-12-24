with Rose.Lists.Values;

package body Rose.Lists.Display is

   use Interfaces;
   use type Rose.Moments.Offset_Function;

   Micro    : constant String :=
     Character'Val (16#C2#) & Character'Val (16#B5#);
   Ellipsis : constant String :=
     Character'Val (16#E2#) & Character'Val (16#80#) & Character'Val (16#A6#);
   --  "µ" and "…", in UTF-8.

   subtype Decimal_Index is Integer range -3 .. 6;
   --  An SI prefix, as a power of 1000: n, µ, m, none, k, M, G, T, P, E.

   function Decimal_Name (Index : Decimal_Index) return String
   is (case Index is
          when -3 => "n",
          when -2 => Micro,
          when -1 => "m",
          when 0  => "",
          when 1  => "k",
          when 2  => "M",
          when 3  => "G",
          when 4  => "T",
          when 5  => "P",
          when 6  => "E");

   subtype Binary_Index is Integer range 0 .. 6;
   --  An IEC prefix, as a power of 1024: none, Ki, Mi, Gi, Ti, Pi, Ei.

   function Binary_Name (Index : Binary_Index) return String
   is (case Index is
          when 0 => "",
          when 1 => "Ki",
          when 2 => "Mi",
          when 3 => "Gi",
          when 4 => "Ti",
          when 5 => "Pi",
          when 6 => "Ei");

   procedure Split_Unit
     (Unit   : String;
      Prefix : out Decimal_Index;
      Base   : out Ada.Strings.Unbounded.Unbounded_String);
   --  Unit as an SI prefix and its base unit, such as "ms" as -1 and "s".
   --  A unit with no prefix, or one that is only a prefix's letter, such
   --  as "m", has prefix 0.

   function Image (Value : Unsigned_64) return String
   is (Rose.Lists.Values.Unsigned_Image (Value));

   function Plain (Text : String) return String;
   --  Text with each control character as a space.

   function Spaces (Count : Natural) return String
   is (1 .. Count => ' ');

   function Fallback
     (Count  : Integer_64;
      Unit  : String)
      return String
   is (Rose.Lists.Values.Signed_Image (Count)
       & (if Unit = "" then "" else " " & Unit));
   --  A moment that isn't one, as a number with no prefixes.

   procedure Seconds_Of
     (Count  : Integer_64;
      Unit  : String;
      Epoch : String;
      Total : out Integer_64;
      Valid : out Boolean);
   --  The moment Count of Unit after Epoch, in whole seconds since
   --  1970-01-01 00:00:00 UTC, rounded down. Valid is False, and Total
   --  0, unless Unit is seconds with an SI prefix, such as "ns", and
   --  Epoch is ISO 8601 UTC, as "1970-01-01T00:00:00Z".

   procedure Civil
     (Total : Integer_64;
      Year  : out Integer_64;
      Month : out Integer_64;
      Day   : out Integer_64;
      Rest  : out Integer_64);
   --  The UTC date of Total seconds since 1970-01-01 00:00:00, and the
   --  seconds into that day (Howard Hinnant's civil_from_days).

   function Padded (Value : Integer_64; Size : Positive) return String;
   --  Value in decimal, with leading zeros to Size digits.

   function Has_Zone_Line (Item : Table) return Boolean
   is (Item.Offset /= null and then Item.Moments and then Item.Rows > 0
       and then Ada.Strings.Unbounded.Length (Item.Zone) > 0
       and then Ada.Strings.Unbounded.To_String (Item.Zone) /= "UTC");
   --  Whether the table ends with a line that names its zone.

   function Local
     (Seconds : Integer_64;
      Offset  : Rose.Moments.Offset_Function)
      return Integer_64;
   --  Seconds since 1970-01-01 00:00:00 UTC moved by Offset's offset at
   --  that moment, so that Civil gives the zone's date and time.

   function Clock_Time (Rest : Integer_64) return String
   is (Padded (Rest / 3_600, 2) & ":" & Padded (Rest / 60 mod 60, 2));
   --  "HH:MM" of Rest seconds into a day.

   ---------
   -- Add --
   ---------

   procedure Add
     (Item  : in out Table;
      Bytes : Storage_Array)
   is
   begin
      for Column in 1 .. Item.Columns loop
         declare
            Text : constant String :=
              Cut (Cell (Item.Schema, Item.Values (Column), Bytes,
                         Item.Now, Item.Offset));
         begin
            Item.Cells.Append (Text);
            Item.Widths (Column) :=
              Natural'Max (Item.Widths (Column), Width (Text));
         end;
      end loop;
      Item.Rows := Item.Rows + 1;
   end Add;

   ----------
   -- Cell --
   ----------

   function Cell
     (Item   : Rose.Lists.Schema.Schema;
      Value  : Positive;
      Bytes  : Storage_Array;
      Now    : Integer_64 := No_Now;
      Offset : Rose.Moments.Offset_Function := null)
      return String
   is
      Unit  : constant String := Item.Value_Unit (Value);
      Epoch : constant String := Item.Value_Epoch (Value);
   begin
      case Item.Value_Kind (Value) is
         when Unsigned_Field =>
            declare
               Count : constant Unsigned_64 :=
                 Item.Get_Unsigned (Value, Bytes);
            begin
               if Epoch /= ""
                 and then Count <= Unsigned_64 (Integer_64'Last)
               then
                  return Short_Moment
                    (Integer_64 (Count), Unit, Epoch, Now, Offset);
               else
                  return Scaled (Count, Unit, Item.Value_Prefixes (Value));
               end if;
            end;

         when Signed_Field =>
            declare
               Count     : constant Integer_64 :=
                 Item.Get_Signed (Value, Bytes);
               Magnitude : constant Unsigned_64 :=
                 (if Count < 0 then Unsigned_64 (-(Count + 1)) + 1
                  else Unsigned_64 (Count));
            begin
               if Epoch /= "" then
                  return Short_Moment
                    (Count, Unit, Epoch, Now, Offset);
               else
                  return (if Count < 0 then "-" else "")
                    & Scaled (Magnitude, Unit, Item.Value_Prefixes (Value));
               end if;
            end;

         when Boolean_Field =>
            return (if Item.Get_Boolean (Value, Bytes) then "true"
                    else "false");

         when Enumeration_Field =>
            return Item.Get_Enumeration (Value, Bytes);

         when String_Field =>
            return Plain (Item.Get_String (Value, Bytes));

         when Record_Field =>
            return "";
      end case;
   exception
      when Format_Error =>
         return "";
   end Cell;

   -----------
   -- Civil --
   -----------

   procedure Civil
     (Total : Integer_64;
      Year  : out Integer_64;
      Month : out Integer_64;
      Day   : out Integer_64;
      Rest  : out Integer_64)
   is
      Days : constant Integer_64 :=
        Total / 86_400 - (if Total < 0 and then Total rem 86_400 /= 0
                          then 1 else 0);
      Z    : constant Integer_64 := Days + 719_468;
      Era  : constant Integer_64 :=
        (if Z >= 0 then Z else Z - 146_096) / 146_097;
      Doe  : constant Integer_64 := Z - Era * 146_097;
      Yoe  : constant Integer_64 :=
        (Doe - Doe / 1_460 + Doe / 36_524 - Doe / 146_096) / 365;
      Doy  : constant Integer_64 :=
        Doe - (365 * Yoe + Yoe / 4 - Yoe / 100);
      Mp   : constant Integer_64 := (5 * Doy + 2) / 153;
   begin
      Rest := Total - Days * 86_400;
      Day := Doy - (153 * Mp + 2) / 5 + 1;
      Month := (if Mp < 10 then Mp + 3 else Mp - 9);
      Year := Yoe + Era * 400 + (if Month <= 2 then 1 else 0);
   end Civil;

   ---------
   -- Cut --
   ---------

   function Cut (Text : String) return String is
      Seen : Natural := 0;
   begin
      if Width (Text) <= Max_Width then
         return Text;
      end if;

      --  Keep the first Max_Width - 1 characters: stop at the byte that
      --  starts the next one.

      for Index in Text'Range loop
         if (Unsigned_8 (Character'Pos (Text (Index))) and 16#C0#) /= 16#80#
         then
            if Seen = Max_Width - 1 then
               return Text (Text'First .. Index - 1) & Ellipsis;
            end if;
            Seen := Seen + 1;
         end if;
      end loop;
      return Text;
   end Cut;

   ----------
   -- Line --
   ----------

   function Line
     (Item  : Table;
      Index : Positive)
      return String
   is
      use Ada.Strings.Unbounded;
      Result : Unbounded_String;
   begin
      if Index = 2 + Item.Rows then
         return "times in " & To_String (Item.Zone);
      end if;

      for Value in 1 .. Item.Columns loop
         declare
            Text : constant String :=
              Item.Cells ((Index - 1) * Item.Columns + Value);
            Pad  : constant Natural := Item.Widths (Value) - Width (Text);
         begin
            if Value > 1 then
               Append (Result, Separator);
            end if;
            if Item.Numeric (Value) then
               Append (Result, Spaces (Pad) & Text);
            else
               Append (Result, Text & Spaces (Pad));
            end if;
         end;
      end loop;

      declare
         Text : constant String := To_String (Result);
         Last : Natural := Text'Last;
      begin
         while Last >= Text'First and then Text (Last) = ' ' loop
            Last := Last - 1;
         end loop;
         return Text (Text'First .. Last);
      end;
   end Line;

   ----------------
   -- Line_Count --
   ----------------

   function Line_Count (Item : Table) return Natural
   is (if Item.Is_Started
       then 1 + Item.Rows + (if Has_Zone_Line (Item) then 1 else 0)
       else 0);

   -----------
   -- Local --
   -----------

   function Local
     (Seconds : Integer_64;
      Offset  : Rose.Moments.Offset_Function)
      return Integer_64
   is
      Last : constant Integer_64 := Integer_64'Last / 1_000_000_000;
   begin
      if Offset = null then
         return Seconds;
      elsif Seconds <= 0 then
         return Seconds + Integer_64 (Offset (0));
      elsif Seconds >= Last then
         return Seconds + Integer_64 (Offset (Integer_64'Last));
      else
         return Seconds + Integer_64 (Offset (Seconds * 1_000_000_000));
      end if;
   end Local;

   ------------
   -- Moment --
   ------------

   function Moment
     (Count  : Integer_64;
      Unit  : String;
      Epoch : String)
      return String
   is
      Total, Year, Month, Day, Rest : Integer_64;
      Valid                         : Boolean;
   begin
      Seconds_Of (Count, Unit, Epoch, Total, Valid);
      if not Valid then
         return Fallback (Count, Unit);
      end if;

      Civil (Total, Year, Month, Day, Rest);
      return Padded (Year, 4) & "-" & Padded (Month, 2)
        & "-" & Padded (Day, 2) & " " & Clock_Time (Rest)
        & ":" & Padded (Rest mod 60, 2);
   end Moment;

   ------------
   -- Padded --
   ------------

   function Padded (Value : Integer_64; Size : Positive) return String is
      Text : constant String :=
        Rose.Lists.Values.Unsigned_Image (Unsigned_64 (abs Value));
   begin
      if Text'Length >= Size then
         return Text;
      else
         return (1 .. Size - Text'Length => '0') & Text;
      end if;
   end Padded;

   -----------
   -- Plain --
   -----------

   function Plain (Text : String) return String is
      Result : String := Text;
   begin
      for Ch of Result loop
         if Character'Pos (Ch) < 32 or else Character'Pos (Ch) = 127 then
            Ch := ' ';
         end if;
      end loop;
      return Result;
   end Plain;

   ------------
   -- Scaled --
   ------------

   function Scaled
     (Count    : Unsigned_64;
      Unit     : String;
      Prefixes : Prefix_Kind)
      return String
   is
      use Ada.Strings.Unbounded;
      Step   : constant Unsigned_64 :=
        (if Prefixes = Binary then 1024 else 1000);
      Start  : Integer := 0;
      Last   : Integer := Binary_Index'Last;
      Base   : Unbounded_String := To_Unbounded_String (Unit);
      K      : Natural := 0;
      B      : Unsigned_64 := 1;
      Q, R   : Unsigned_64;
      N      : Unsigned_64;

      function Suffix return String
      is (" " & (if Prefixes = Binary then Binary_Name (Start + K)
                 else Decimal_Name (Start + K))
          & To_String (Base));

   begin
      if Unit = "" then
         return Image (Count);
      elsif Prefixes = No_Prefixes then
         return Image (Count) & " " & Unit;
      end if;

      if Prefixes = Decimal then
         declare
            Prefix : Decimal_Index;
         begin
            Split_Unit (Unit, Prefix, Base);
            Start := Prefix;
            Last := Decimal_Index'Last;
         end;
      end if;

      --  The largest prefix whose step the count reaches.

      while Start + K < Last and then Count / B >= Step loop
         B := B * Step;
         K := K + 1;
      end loop;

      if K = 0 then
         return Image (Count) & " " & Unit;
      end if;

      --  Three significant figures: one decimal below 10, and whole
      --  numbers above, rounded half up. A count that rounds to 1000 or
      --  more moves to the next prefix.

      loop
         Q := Count / B;
         R := Count mod B;
         if Q < 10 then
            declare
               Tenths : constant Unsigned_64 :=
                 Q * 10 + (R * 10 + B / 2) / B;
            begin
               if Tenths < 100 then
                  return Image (Tenths / 10) & "." & Image (Tenths mod 10)
                    & Suffix;
               end if;
            end;
         end if;
         N := Q + (if R >= B - R then 1 else 0);
         exit when N < 1000 or else Start + K >= Last;
         K := K + 1;
         B := B * Step;
      end loop;
      return Image (N) & Suffix;
   end Scaled;

   ----------------
   -- Seconds_Of --
   ----------------

   procedure Seconds_Of
     (Count  : Integer_64;
      Unit  : String;
      Epoch : String;
      Total : out Integer_64;
      Valid : out Boolean)
   is
      function Digits_At (First, Last : Positive) return Integer_64;
      --  The decimal number in Epoch (First .. Last), or -1 if it isn't
      --  one.

      function Days_From_Civil (Y, M, D : Integer_64) return Integer_64;
      --  Days since 1970-01-01 of the date Y-M-D (Howard Hinnant's
      --  algorithm).

      ---------------------
      -- Days_From_Civil --
      ---------------------

      function Days_From_Civil (Y, M, D : Integer_64) return Integer_64 is
         Year : constant Integer_64 := (if M <= 2 then Y - 1 else Y);
         Era  : constant Integer_64 :=
           (if Year >= 0 then Year else Year - 399) / 400;
         Yoe  : constant Integer_64 := Year - Era * 400;
         Doy  : constant Integer_64 :=
           (153 * (if M > 2 then M - 3 else M + 9) + 2) / 5 + D - 1;
         Doe  : constant Integer_64 := Yoe * 365 + Yoe / 4 - Yoe / 100 + Doy;
      begin
         return Era * 146097 + Doe - 719468;
      end Days_From_Civil;

      ---------------
      -- Digits_At --
      ---------------

      function Digits_At (First, Last : Positive) return Integer_64 is
         Result : Integer_64 := 0;
      begin
         for Index in First .. Last loop
            if Epoch (Epoch'First + Index - 1) not in '0' .. '9' then
               return -1;
            end if;
            Result := Result * 10
              + Character'Pos (Epoch (Epoch'First + Index - 1))
              - Character'Pos ('0');
         end loop;
         return Result;
      end Digits_At;

      Divisor : Integer_64;
   begin
      Total := 0;
      Valid := False;

      if Unit = "s" then
         Divisor := 1;
      elsif Unit = "ms" then
         Divisor := 1_000;
      elsif Unit = Micro & "s" or else Unit = "us" then
         Divisor := 1_000_000;
      elsif Unit = "ns" then
         Divisor := 1_000_000_000;
      else
         return;
      end if;

      --  "YYYY-MM-DDTHH:MM:SSZ"

      if Epoch'Length /= 20
        or else Epoch (Epoch'First + 4) /= '-'
        or else Epoch (Epoch'First + 7) /= '-'
        or else Epoch (Epoch'First + 10) /= 'T'
        or else Epoch (Epoch'First + 13) /= ':'
        or else Epoch (Epoch'First + 16) /= ':'
        or else Epoch (Epoch'First + 19) /= 'Z'
      then
         return;
      end if;

      declare
         Year    : constant Integer_64 := Digits_At (1, 4);
         Month   : constant Integer_64 := Digits_At (6, 7);
         Day     : constant Integer_64 := Digits_At (9, 10);
         Hour    : constant Integer_64 := Digits_At (12, 13);
         Minute  : constant Integer_64 := Digits_At (15, 16);
         Second  : constant Integer_64 := Digits_At (18, 19);
      begin
         if Year < 0 or else Month not in 1 .. 12 or else Day not in 1 .. 31
           or else Hour not in 0 .. 23 or else Minute not in 0 .. 59
           or else Second not in 0 .. 59
         then
            return;
         end if;

         declare
            Whole : constant Integer_64 :=
              Count / Divisor
              - (if Count < 0 and then Count rem Divisor /= 0 then 1 else 0);
            --  Seconds after the epoch, rounded down.
         begin
            Total :=
              Days_From_Civil (Year, Month, Day) * 86_400
              + Hour * 3_600 + Minute * 60 + Second + Whole;
            Valid := True;
         end;
      end;
   end Seconds_Of;

   -------------
   -- Set_Now --
   -------------

   procedure Set_Now
     (Item : in out Table;
      Now  : Integer_64)
   is
   begin
      Item.Now := Now;
   end Set_Now;

   --------------
   -- Set_Zone --
   --------------

   procedure Set_Zone
     (Item   : in out Table;
      Offset : Rose.Moments.Offset_Function;
      Name   : String)
   is
   begin
      Item.Offset := Offset;
      Item.Zone := Ada.Strings.Unbounded.To_Unbounded_String (Name);
   end Set_Zone;

   ------------------
   -- Short_Moment --
   ------------------

   function Short_Moment
     (Count  : Integer_64;
      Unit   : String;
      Epoch  : String;
      Now    : Integer_64 := No_Now;
      Offset : Rose.Moments.Offset_Function := null)
      return String
   is
      Total, Year, Month, Day, Rest : Integer_64;
      Valid                         : Boolean;
   begin
      Seconds_Of (Count, Unit, Epoch, Total, Valid);
      if not Valid then
         return Fallback (Count, Unit);
      elsif Count = 0 then
         return "unknown";
      end if;

      Civil (Local (Total, Offset), Year, Month, Day, Rest);

      declare
         Date : constant String :=
           Padded (Year, 4) & "-" & Padded (Month, 2) & "-" & Padded (Day, 2);
         Time : constant String := Clock_Time (Rest);
      begin
         if Now = No_Now then
            return Date & " " & Time;
         end if;

         declare
            Seconds : constant Integer_64 :=
              Now / 1_000_000_000
              - (if Now < 0 and then Now rem 1_000_000_000 /= 0 then 1
                 else 0);
            Now_Year, Now_Month, Now_Day, Now_Rest : Integer_64;
         begin
            Civil
              (Local (Seconds, Offset), Now_Year, Now_Month, Now_Day,
               Now_Rest);
            if Year /= Now_Year then
               return Date;
            elsif Month = Now_Month and then Day = Now_Day then
               return Time;
            else
               return Padded (Month, 2) & "-" & Padded (Day, 2) & " " & Time;
            end if;
         end;
      end;
   end Short_Moment;

   ----------------
   -- Split_Unit --
   ----------------

   procedure Split_Unit
     (Unit   : String;
      Prefix : out Decimal_Index;
      Base   : out Ada.Strings.Unbounded.Unbounded_String)
   is
   begin
      for Index in Decimal_Index loop
         declare
            Name : constant String := Decimal_Name (Index);
         begin
            if Index /= 0
              and then Unit'Length > Name'Length
              and then Unit (Unit'First .. Unit'First + Name'Length - 1)
                = Name
            then
               Prefix := Index;
               Base := Ada.Strings.Unbounded.To_Unbounded_String
                 (Unit (Unit'First + Name'Length .. Unit'Last));
               return;
            end if;
         end;
      end loop;
      Prefix := 0;
      Base := Ada.Strings.Unbounded.To_Unbounded_String (Unit);
   end Split_Unit;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item    : in out Table;
      Header  : Storage_Array;
      Columns : String := "";
      Lenient : Boolean := False)
   is
      function Lower (Text : String) return String;
      --  Text, with its ASCII capitals in lower case, as value names are.

      function Trim (Text : String) return String;
      --  Text without the spaces around it.

      procedure Choose (Name : String);
      --  Add the columns of the values that Name names.

      ------------
      -- Choose --
      ------------

      procedure Choose (Name : String) is
         Key   : constant String := Lower (Trim (Name));
         Found : Boolean := False;
      begin
         if Key = "" then
            if Lenient then
               return;
            end if;
            raise Column_Error with "a column has no name";
         end if;

         for Value in 1 .. Item.Schema.Value_Count loop
            declare
               Path : constant String := Item.Schema.Value_Name (Value);
            begin
               if Path = Key
                 or else (Path'Length > Key'Length
                          and then Path (Path'First
                                         .. Path'First + Key'Length - 1)
                                     = Key
                          and then Path (Path'First + Key'Length) = '.')
               then
                  Item.Values.Append (Value);
                  Found := True;
               end if;
            end;
         end loop;

         if not Found and then not Lenient then
            raise Column_Error with "the records have no field '"
              & Trim (Name) & "'";
         end if;
      end Choose;

      -----------
      -- Lower --
      -----------

      function Lower (Text : String) return String is
         Result : String := Text;
      begin
         for Ch of Result loop
            if Ch in 'A' .. 'Z' then
               Ch := Character'Val (Character'Pos (Ch) + 32);
            end if;
         end loop;
         return Result;
      end Lower;

      ----------
      -- Trim --
      ----------

      function Trim (Text : String) return String is
         First : Positive := Text'First;
         Last  : Natural := Text'Last;
      begin
         while First <= Last and then Text (First) = ' ' loop
            First := First + 1;
         end loop;
         while Last >= First and then Text (Last) = ' ' loop
            Last := Last - 1;
         end loop;
         return Text (First .. Last);
      end Trim;

   begin
      Item.Is_Started := False;
      Item.Schema := Rose.Lists.Schema.Read (Header);
      Item.Values.Clear;

      if Trim (Columns) /= "" then
         declare
            Start : Positive := Columns'First;
         begin
            for Index in Columns'First .. Columns'Last + 1 loop
               if Index > Columns'Last or else Columns (Index) = ',' then
                  Choose (Columns (Start .. Index - 1));
                  Start := Index + 1;
               end if;
            end loop;
         end;
      end if;

      --  No columns, or none that the records have: every value.

      if Item.Values.Is_Empty then
         for Value in 1 .. Item.Schema.Value_Count loop
            Item.Values.Append (Value);
         end loop;
      end if;

      Item.Columns := Natural (Item.Values.Length);
      Item.Rows := 0;
      Item.Cells.Clear;
      Item.Widths.Clear;
      Item.Numeric.Clear;
      for Column in 1 .. Item.Columns loop
         declare
            Value : constant Positive := Item.Values (Column);
            Name  : constant String := Cut (Item.Schema.Value_Name (Value));
         begin
            Item.Cells.Append (Name);
            Item.Widths.Append (Width (Name));
            Item.Numeric.Append
              (Item.Schema.Value_Kind (Value) in Unsigned_Field | Signed_Field
               and then Item.Schema.Value_Epoch (Value) = "");
         end;
      end loop;

      Item.Moments := False;
      for Value of Item.Values loop
         if Item.Schema.Value_Kind (Value) in Unsigned_Field | Signed_Field
           and then Item.Schema.Value_Epoch (Value) /= ""
         then
            Item.Moments := True;
         end if;
      end loop;
      Item.Is_Started := True;
   end Start;

   -----------
   -- Width --
   -----------

   function Width (Text : String) return Natural is
      Count : Natural := 0;
   begin
      for Ch of Text loop
         if (Unsigned_8 (Character'Pos (Ch)) and 16#C0#) /= 16#80# then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Width;

end Rose.Lists.Display;
