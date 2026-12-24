package body Rose.Time_Zones is

   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;

   subtype Element_Offset is Ada.Streams.Stream_Element_Offset;

   Seconds_Per_Day : constant := 86_400;

   Limit : constant Seconds := 2 ** 40;
   --  The moments that the rule is worked out for are kept within Limit
   --  of 1970, some 34,000 years, so that its arithmetic can't overflow.

   Header_Size : constant := 44;
   --  "TZif", the version, 15 bytes unused, and six 32-bit counts.

   type Counts is
      record
         UT_Indicators   : Element_Offset;
         Std_Indicators  : Element_Offset;
         Leap_Seconds    : Element_Offset;
         Transitions     : Element_Offset;
         Types           : Element_Offset;
         Characters      : Element_Offset;
      end record;

   function Clamp (T : Seconds) return Seconds
   is (Seconds'Max (-Limit, Seconds'Min (Limit, T)));

   function Floor_Divide
     (Left  : Seconds;
      Right : Seconds)
      return Seconds
   is (if Left >= 0 then Left / Right else (Left - Right + 1) / Right);

   function Days_From_Civil
     (Year  : Seconds;
      Month : Positive;
      Day   : Positive)
      return Seconds;
   --  The day Year-Month-Day, in days since 1970-01-01, in the proleptic
   --  Gregorian calendar.

   function Year_Of_Day (Day : Seconds) return Seconds;
   --  The year of the day Day, in days since 1970-01-01.

   function Is_Leap (Year : Seconds) return Boolean
   is (Year mod 4 = 0 and then (Year mod 100 /= 0 or else Year mod 400 = 0));

   function Rule_Day
     (Rule : Change_Rule;
      Year : Seconds)
      return Seconds;
   --  The day of Year that Rule names, in days since 1970-01-01.

   function Change_Time
     (Rule   : Change_Rule;
      Year   : Seconds;
      Offset : Offset_Seconds)
      return Seconds
   is (Rule_Day (Rule, Year) * Seconds_Per_Day + Seconds (Rule.Time)
       - Seconds (Offset));
   --  The moment of Rule's change in Year, whose time is in the local
   --  time with Offset.

   function In_DST
     (Footer : Rule_Record;
      T      : Seconds)
      return Boolean;
   --  Whether Footer has daylight saving at T.

   function Footer_Offset
     (Footer : Rule_Record;
      T      : Seconds)
      return Offset_Seconds
   is (if In_DST (Footer, T) then Footer.DST else Footer.Std);

   function Footer_Until
     (Footer  : Rule_Record;
      T       : Seconds;
      Current : Offset_Seconds)
      return Seconds;
   --  The first moment after T at which Footer's offset isn't Current, or
   --  Never.

   function Index_At
     (Item : Zone;
      T    : Seconds)
      return Natural;
   --  The index of the last change at or before T, or 0 if there is none.

   function Uses_Footer
     (Item  : Zone;
      Index : Natural)
      return Boolean
   is (Item.Footer.Present and then Index = Item.Transition_Count);
   --  Whether a moment whose last change is Index is after the changes,
   --  so that the rule gives its local time.

   function Type_At
     (Item  : Zone;
      Index : Natural)
      return Local_Time_Type
   is (if Index = 0 then Item.Local_Types (0)
       else Item.Local_Types (Item.Types (Index)));
   --  The local time type from the change Index, or the first type before
   --  the first change (RFC 8536, section 3.2).

   procedure Parse_Rule
     (Text   : String;
      Footer : out Rule_Record);
   --  Read the TZ string Text into Footer. Raises Format_Error.

   ------------------
   -- Abbreviation --
   ------------------

   function Abbreviation
     (Item    : Zone;
      At_Time : Seconds)
      return String
   is
      Index : constant Natural := Index_At (Item, At_Time);
   begin
      if Uses_Footer (Item, Index) then
         declare
            Name : constant Abbreviation_Range :=
              (if In_DST (Item.Footer, At_Time)
               then Item.Footer.DST_Name
               else Item.Footer.Std_Name);
         begin
            return Item.Rule_Text (Name.First .. Name.Last);
         end;
      end if;

      declare
         First : constant Positive := Type_At (Item, Index).Abbr_Index + 1;
         Last  : Natural := First - 1;
      begin
         while Last < Item.Names'Last
           and then Item.Names (Last + 1) /= Character'Val (0)
         loop
            Last := Last + 1;
         end loop;
         return Item.Names (First .. Last);
      end;
   end Abbreviation;

   ---------------------
   -- Days_From_Civil --
   ---------------------

   function Days_From_Civil
     (Year  : Seconds;
      Month : Positive;
      Day   : Positive)
      return Seconds
   is
      --  Howard Hinnant's days_from_civil, with eras of 400 years.
      Y   : constant Seconds := (if Month <= 2 then Year - 1 else Year);
      Era : constant Seconds := Floor_Divide (Y, 400);
      YoE : constant Seconds := Y - Era * 400;
      M   : constant Seconds :=
        (if Month > 2 then Seconds (Month) - 3 else Seconds (Month) + 9);
      DoY : constant Seconds := (153 * M + 2) / 5 + Seconds (Day) - 1;
      DoE : constant Seconds := YoE * 365 + YoE / 4 - YoE / 100 + DoY;
   begin
      return Era * 146_097 + DoE - 719_468;
   end Days_From_Civil;

   ------------------
   -- Footer_Until --
   ------------------

   function Footer_Until
     (Footer  : Rule_Record;
      T       : Seconds;
      Current : Offset_Seconds)
      return Seconds
   is
      From   : constant Seconds := Clamp (T);
      Year   : constant Seconds :=
        Year_Of_Day (Floor_Divide (From, Seconds_Per_Day));
      Result : Seconds := Never;

      procedure Try (Moment : Seconds);
      --  Take Moment if it is after From, before any found so far, and
      --  the offset there isn't Current.

      ---------
      -- Try --
      ---------

      procedure Try (Moment : Seconds) is
      begin
         if Moment > From and then Moment < Result
           and then Footer_Offset (Footer, Moment) /= Current
         then
            Result := Moment;
         end if;
      end Try;

   begin
      if not Footer.Has_DST or else Footer.Std = Footer.DST then
         return Never;
      end if;

      --  The offset changes only at a start or an end of daylight saving.
      --  Each year has one of each, so the next change that moves the
      --  offset is within the next two years, unless every one leaves it
      --  as it was, as when daylight saving lasts all year.

      for Y in Year - 1 .. Year + 2 loop
         Try (Change_Time (Footer.Start, Y, Footer.Std));
         Try (Change_Time (Footer.Finish, Y, Footer.DST));
      end loop;
      return Result;
   end Footer_Until;

   ------------
   -- In_DST --
   ------------

   function In_DST
     (Footer : Rule_Record;
      T      : Seconds)
      return Boolean
   is
      Moment : constant Seconds := Clamp (T);
      Year   : constant Seconds :=
        Year_Of_Day (Floor_Divide (Moment, Seconds_Per_Day));
   begin
      if not Footer.Has_DST then
         return False;
      end if;

      --  Daylight saving runs from a start to the next end: in the same
      --  year north of the equator, and in the next south of it, where
      --  the year begins in daylight saving.

      for Y in Year - 1 .. Year + 1 loop
         declare
            Start  : constant Seconds :=
              Change_Time (Footer.Start, Y, Footer.Std);
            Finish : Seconds :=
              Change_Time (Footer.Finish, Y, Footer.DST);
         begin
            if Finish <= Start then
               Finish := Change_Time (Footer.Finish, Y + 1, Footer.DST);
            end if;
            if Start <= Moment and then Moment < Finish then
               return True;
            end if;
         end;
      end loop;
      return False;
   end In_DST;

   --------------
   -- Index_At --
   --------------

   function Index_At
     (Item : Zone;
      T    : Seconds)
      return Natural
   is
      Low  : Natural := 0;
      High : Natural := Item.Transition_Count;
   begin
      --  Times (1 .. Low) are at or before T, and Times (High + 1 ..)
      --  after it.

      while Low < High loop
         declare
            Middle : constant Positive := (Low + High + 1) / 2;
         begin
            if Item.Times (Middle) <= T then
               Low := Middle;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;
      return Low;
   end Index_At;

   ----------
   -- Load --
   ----------

   function Load (Data : Ada.Streams.Stream_Element_Array) return Zone is

      Position : Element_Offset := Data'First;

      procedure Need (Count : Element_Offset);
      --  Raise unless Data has Count more bytes from Position.

      function Read_Word return Element_Offset;
      --  The unsigned 32-bit big-endian number at Position, after which
      --  Position is.

      function Read_Signed (Size : Positive) return Seconds;
      --  The signed big-endian number of Size bytes at Position.

      procedure Read_Header (Item : out Counts);
      --  Read a header at Position, and check its magic and version.

      ----------
      -- Need --
      ----------

      procedure Need (Count : Element_Offset) is
      begin
         if Count < 0 or else Data'Last - Position + 1 < Count then
            raise Format_Error with "the file ends early";
         end if;
      end Need;

      -----------------
      -- Read_Header --
      -----------------

      procedure Read_Header (Item : out Counts) is
         Magic : constant Ada.Streams.Stream_Element_Array :=
           (Character'Pos ('T'), Character'Pos ('Z'),
            Character'Pos ('i'), Character'Pos ('f'));
      begin
         Need (Header_Size);
         if Data (Position .. Position + 3) /= Magic then
            raise Format_Error with "not a TZif file";
         end if;
         if Data (Position + 4) < Character'Pos ('2') then
            raise Format_Error with "TZif version 1 isn't read";
         end if;
         Position := Position + 20;
         Item.UT_Indicators := Read_Word;
         Item.Std_Indicators := Read_Word;
         Item.Leap_Seconds := Read_Word;
         Item.Transitions := Read_Word;
         Item.Types := Read_Word;
         Item.Characters := Read_Word;
      end Read_Header;

      -----------------
      -- Read_Signed --
      -----------------

      function Read_Signed (Size : Positive) return Seconds is
         Value : Seconds;
      begin
         Need (Element_Offset (Size));

         --  The top byte gives the sign, and the rest are added to it.

         Value := Seconds (Data (Position));
         if Value >= 128 then
            Value := Value - 256;
         end if;
         for I in 1 .. Size - 1 loop
            Value := Value * 256
              + Seconds (Data (Position + Element_Offset (I)));
         end loop;
         Position := Position + Element_Offset (Size);
         return Value;
      end Read_Signed;

      ---------------
      -- Read_Word --
      ---------------

      function Read_Word return Element_Offset is
         Value : Element_Offset := 0;
      begin
         Need (4);
         for I in Element_Offset range 0 .. 3 loop
            Value := Value * 256 + Element_Offset (Data (Position + I));
         end loop;
         Position := Position + 4;
         return Value;
      end Read_Word;

      V1 : Counts;
      V2 : Counts;

   begin
      Read_Header (V1);

      --  The version 1 data, with 32-bit times, which isn't read. Each
      --  count is checked before it is multiplied, so that the sum can't
      --  overflow.

      Need (V1.UT_Indicators);
      Need (V1.Std_Indicators);
      Need (V1.Leap_Seconds);
      Need (V1.Transitions);
      Need (V1.Types);
      Need (V1.Characters);
      Need (V1.Transitions * 5 + V1.Types * 6 + V1.Characters
            + V1.Leap_Seconds * 8 + V1.Std_Indicators + V1.UT_Indicators);
      Position := Position
        + V1.Transitions * 5 + V1.Types * 6 + V1.Characters
        + V1.Leap_Seconds * 8 + V1.Std_Indicators + V1.UT_Indicators;

      Read_Header (V2);

      if V2.Transitions > Max_Transitions then
         raise Format_Error with "too many changes";
      elsif V2.Types = 0 or else V2.Types > Max_Types then
         raise Format_Error with "no local time types, or too many";
      elsif V2.Characters > Max_Abbreviations then
         raise Format_Error with "too many characters of abbreviations";
      end if;
      Need (V2.Leap_Seconds);
      Need (V2.UT_Indicators);
      Need (V2.Std_Indicators);

      declare
         Count : constant Natural := Natural (V2.Transitions);
         Types : constant Positive := Positive (V2.Types);
         Chars : constant Natural := Natural (V2.Characters);

         Times      : Transition_Times (1 .. Count);
         Indices    : Transition_Types (1 .. Count);
         Local      : Type_Array (0 .. Types - 1);
         Names      : String (1 .. Chars);
         Rule_First : Element_Offset;
         Rule_Last  : Element_Offset;
      begin
         for I in Times'Range loop
            Times (I) := Read_Signed (8);
            if I > 1 and then Times (I) <= Times (I - 1) then
               raise Format_Error with "changes out of order";
            end if;
         end loop;

         Need (Element_Offset (Count));
         for I in Indices'Range loop
            Indices (I) := Natural (Data (Position));
            Position := Position + 1;
            if Indices (I) >= Types then
               raise Format_Error with "a change's type is out of range";
            end if;
         end loop;

         for I in Local'Range loop
            declare
               Offset : constant Seconds := Read_Signed (4);
            begin
               if Offset not in
                 Seconds (Offset_Seconds'First)
                 .. Seconds (Offset_Seconds'Last)
               then
                  raise Format_Error with "an offset is out of range";
               end if;
               Need (2);
               Local (I) :=
                 (Offset     => Offset_Seconds (Offset),
                  Is_DST     => Data (Position) /= 0,
                  Abbr_Index => Natural (Data (Position + 1)));
               Position := Position + 2;
               if Local (I).Abbr_Index >= Chars then
                  raise Format_Error with "an abbreviation is out of range";
               end if;
            end;
         end loop;

         Need (Element_Offset (Chars));
         for I in Names'Range loop
            Names (I) := Character'Val (Data (Position));
            Position := Position + 1;
         end loop;

         --  Leap seconds, and the indicators of whether a change's time
         --  is standard or local, which only matter to a reader that
         --  makes its own rules from them.

         Need (V2.Leap_Seconds * 12 + V2.Std_Indicators
               + V2.UT_Indicators);
         Position := Position + V2.Leap_Seconds * 12
           + V2.Std_Indicators + V2.UT_Indicators;

         --  The footer: the rule between two new lines.

         Need (1);
         if Data (Position) /= Character'Pos (ASCII.LF) then
            raise Format_Error with "no footer";
         end if;
         Rule_First := Position + 1;
         Rule_Last := Rule_First - 1;
         loop
            Position := Rule_Last + 1;
            Need (1);
            exit when Data (Position) = Character'Pos (ASCII.LF);
            Rule_Last := Position;
            if Rule_Last - Rule_First + 1 > Max_Footer then
               raise Format_Error with "the rule is too long";
            end if;
         end loop;

         declare
            Text : String (1 .. Natural (Rule_Last - Rule_First + 1));
         begin
            for I in Text'Range loop
               Text (I) :=
                 Character'Val (Data (Rule_First + Element_Offset (I) - 1));
            end loop;

            return Result : Zone
              (Transition_Count   => Count,
               Last_Type          => Types - 1,
               Abbreviation_Count => Chars,
               Rule_Length        => Text'Length)
            do
               Result.Times := Times;
               Result.Types := Indices;
               Result.Local_Types := Local;
               Result.Names := Names;
               Result.Rule_Text := Text;
               if Text'Length > 0 then
                  Parse_Rule (Text, Result.Footer);
               end if;
            end return;
         end;
      end;
   end Load;

   ------------------
   -- Offset_Until --
   ------------------

   function Offset_Until
     (Item    : Zone;
      At_Time : Seconds)
      return Seconds
   is
      Current : constant Integer := UTC_Offset (Item, At_Time);
      Index   : constant Natural := Index_At (Item, At_Time);
      Last    : constant Natural := Item.Transition_Count;
   begin
      if Uses_Footer (Item, Index) then
         return Footer_Until
           (Item.Footer, At_Time, Offset_Seconds (Current));
      end if;

      for I in Index + 1 .. Last loop
         if Integer (Item.Local_Types (Item.Types (I)).Offset) /= Current
         then
            return Item.Times (I);
         end if;
      end loop;

      --  No listed change moves the offset. After the last, the rule
      --  gives the changes.

      if not Item.Footer.Present then
         return Never;
      elsif Last > 0
        and then Integer (Footer_Offset (Item.Footer, Item.Times (Last)))
                 /= Current
      then
         return Item.Times (Last);
      else
         return Footer_Until
           (Item.Footer,
            (if Last = 0 then At_Time
             else Seconds'Max (At_Time, Item.Times (Last))),
            Offset_Seconds (Current));
      end if;
   end Offset_Until;

   ----------------
   -- Parse_Rule --
   ----------------

   procedure Parse_Rule
     (Text   : String;
      Footer : out Rule_Record)
   is
      Position : Positive := Text'First;

      function At_End return Boolean is (Position > Text'Last);

      function Next_Is (Ch : Character) return Boolean
      is (not At_End and then Text (Position) = Ch);

      procedure Expect (Ch : Character);
      --  Skip Ch, or raise.

      function Number (Max : Natural) return Natural;
      --  The decimal number at Position, at most Max.

      procedure Name (Item : out Abbreviation_Range);
      --  A name: letters, or anything between < and >.

      function Time
        (Max_Hours : Natural;
         Signed    : Boolean)
         return Integer;
      --  [+|-]hh[:mm[:ss]], in seconds, with hours at most Max_Hours. A
      --  sign is allowed only if Signed.

      procedure Date (Rule : out Change_Rule);
      --  Jn, n or Mm.w.d, then an optional /time.

      ----------
      -- Date --
      ----------

      procedure Date (Rule : out Change_Rule) is
      begin
         if Next_Is ('J') then
            Position := Position + 1;
            Rule := (Kind => Julian_No_Leap, Day => Number (365),
                     others => <>);
            if Rule.Day = 0 then
               raise Format_Error with "the rule's day J0";
            end if;
         elsif Next_Is ('M') then
            Position := Position + 1;
            Rule.Kind := Month_Week_Day;
            Rule.Month := Number (12);
            Expect ('.');
            Rule.Week := Number (5);
            Expect ('.');
            Rule.Day := Number (6);
            if Rule.Month = 0 or else Rule.Week = 0 then
               raise Format_Error with "the rule's month or week is 0";
            end if;
         else
            Rule := (Kind => Zero_Based_Day, Day => Number (365),
                     others => <>);
         end if;

         Rule.Time := 7200;
         if Next_Is ('/') then
            Position := Position + 1;
            Rule.Time := Time (167, True);
         end if;
      end Date;

      ------------
      -- Expect --
      ------------

      procedure Expect (Ch : Character) is
      begin
         if not Next_Is (Ch) then
            raise Format_Error with "the rule needs '" & Ch & "'";
         end if;
         Position := Position + 1;
      end Expect;

      ----------
      -- Name --
      ----------

      procedure Name (Item : out Abbreviation_Range) is
      begin
         if Next_Is ('<') then
            Position := Position + 1;
            Item.First := Position;
            while not At_End and then Text (Position) /= '>' loop
               Position := Position + 1;
            end loop;
            Item.Last := Position - 1;
            Expect ('>');
         else
            Item.First := Position;
            while not At_End
              and then Text (Position) in 'A' .. 'Z' | 'a' .. 'z'
            loop
               Position := Position + 1;
            end loop;
            Item.Last := Position - 1;
         end if;
         if Item.Last < Item.First then
            raise Format_Error with "the rule has an empty name";
         end if;
      end Name;

      ------------
      -- Number --
      ------------

      function Number (Max : Natural) return Natural is
         Value : Natural := 0;
         Start : constant Positive := Position;
      begin
         while not At_End and then Text (Position) in '0' .. '9' loop
            Value := Value * 10
              + (Character'Pos (Text (Position)) - Character'Pos ('0'));
            if Value > Max then
               raise Format_Error with "a number in the rule is too large";
            end if;
            Position := Position + 1;
         end loop;
         if Position = Start then
            raise Format_Error with "the rule needs a number";
         end if;
         return Value;
      end Number;

      ----------
      -- Time --
      ----------

      function Time
        (Max_Hours : Natural;
         Signed    : Boolean)
         return Integer
      is
         Negative : Boolean := False;
         Value    : Integer;
      begin
         if Next_Is ('+') or else Next_Is ('-') then
            if not Signed then
               raise Format_Error with "a sign in the rule's time";
            end if;
            Negative := Text (Position) = '-';
            Position := Position + 1;
         end if;

         Value := Number (Max_Hours) * 3600;
         if Next_Is (':') then
            Position := Position + 1;
            Value := Value + Number (59) * 60;
            if Next_Is (':') then
               Position := Position + 1;
               Value := Value + Number (59);
            end if;
         end if;
         return (if Negative then -Value else Value);
      end Time;

   begin
      Footer := (Present => True, others => <>);

      --  The offsets of a TZ string are west of UTC: CET-1 is an hour
      --  ahead of UTC.

      Name (Footer.Std_Name);
      Footer.Std := -Offset_Seconds (Time (24, True));
      if At_End then
         return;
      end if;

      Footer.Has_DST := True;
      Name (Footer.DST_Name);
      if not At_End and then not Next_Is (',') then
         Footer.DST := -Offset_Seconds (Time (24, True));
      else
         Footer.DST := Footer.Std + 3600;
      end if;

      if At_End then

         --  POSIX leaves the changes to the system when the string has
         --  none. zic always writes them, so this is only a fallback: the
         --  United States' rule, as most systems take.

         Footer.Start :=
           (Kind => Month_Week_Day, Month => 3, Week => 2, Day => 0,
            Time => 7200);
         Footer.Finish :=
           (Kind => Month_Week_Day, Month => 11, Week => 1, Day => 0,
            Time => 7200);
         return;
      end if;

      Expect (',');
      Date (Footer.Start);
      Expect (',');
      Date (Footer.Finish);
      if not At_End then
         raise Format_Error with "the rule has more after its changes";
      end if;
   end Parse_Rule;

   ----------
   -- Rule --
   ----------

   function Rule (Item : Zone) return String is
   begin
      return Item.Rule_Text;
   end Rule;

   --------------
   -- Rule_Day --
   --------------

   function Rule_Day
     (Rule : Change_Rule;
      Year : Seconds)
      return Seconds
   is
      January_1 : constant Seconds := Days_From_Civil (Year, 1, 1);
   begin
      case Rule.Kind is
         when Julian_No_Leap =>
            return January_1 + Seconds (Rule.Day) - 1
              + (if Is_Leap (Year) and then Rule.Day >= 60 then 1 else 0);

         when Zero_Based_Day =>
            return January_1 + Seconds (Rule.Day);

         when Month_Week_Day =>
            declare
               First   : constant Seconds :=
                 Days_From_Civil (Year, Rule.Month, 1);
               After   : constant Seconds :=
                 (if Rule.Month = 12
                  then Days_From_Civil (Year + 1, 1, 1)
                  else Days_From_Civil (Year, Rule.Month + 1, 1));
               Weekday : constant Seconds := (First + 4) mod 7;
               --  1970-01-01 was a Thursday, and Sunday is 0.
               Day     : Seconds :=
                 First + (Seconds (Rule.Day) - Weekday) mod 7
                 + Seconds (Rule.Week - 1) * 7;
            begin
               while Day >= After loop
                  Day := Day - 7;
               end loop;
               return Day;
            end;
      end case;
   end Rule_Day;

   ----------------
   -- UTC_Offset --
   ----------------

   function UTC_Offset
     (Item    : Zone;
      At_Time : Seconds)
      return Integer
   is
      Index : constant Natural := Index_At (Item, At_Time);
   begin
      if Uses_Footer (Item, Index) then
         return Integer (Footer_Offset (Item.Footer, At_Time));
      else
         return Integer (Type_At (Item, Index).Offset);
      end if;
   end UTC_Offset;

   -----------------
   -- Year_Of_Day --
   -----------------

   function Year_Of_Day (Day : Seconds) return Seconds is
      --  Howard Hinnant's civil_from_days, for the year alone.
      Z     : constant Seconds := Day + 719_468;
      Era   : constant Seconds := Floor_Divide (Z, 146_097);
      DoE   : constant Seconds := Z - Era * 146_097;
      YoE   : constant Seconds :=
        (DoE - DoE / 1460 + DoE / 36_524 - DoE / 146_096) / 365;
      DoY   : constant Seconds := DoE - (365 * YoE + YoE / 4 - YoE / 100);
      MP    : constant Seconds := (5 * DoY + 2) / 153;
      Month : constant Seconds := (if MP < 10 then MP + 3 else MP - 9);
   begin
      return YoE + Era * 400 + (if Month <= 2 then 1 else 0);
   end Year_Of_Day;

end Rose.Time_Zones;
