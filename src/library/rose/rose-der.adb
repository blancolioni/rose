package body Rose.DER
  with SPARK_Mode
is

   type Wide_Count is range 0 .. 2 ** 32;
   --  A length of four bytes, which Storage_Count may not hold.

   function Is_Digit (Octet : Storage_Element) return Boolean
   is (Octet in 48 .. 57);

   function Two_Digits
     (Data : Storage_Array;
      At_Index : Storage_Offset)
      return Natural
   is (Natural (Data (At_Index) - 48) * 10
       + Natural (Data (At_Index + 1) - 48))
     with Pre  => At_Index >= Data'First
                    and then At_Index < Data'Last
                    and then Is_Digit (Data (At_Index))
                    and then Is_Digit (Data (At_Index + 1)),
          Post => Two_Digits'Result <= 99;

   function Days_In_Month
     (Year  : Natural;
      Month : Positive)
      return Positive
   is (case Month is
          when 4 | 6 | 9 | 11 => 30,
          when 2 =>
            (if Year mod 4 = 0
               and then (Year mod 100 /= 0 or else Year mod 400 = 0)
             then 29 else 28),
          when others => 31)
     with Pre  => Month <= 12,
          Post => Days_In_Month'Result in 28 .. 31;

   function Days_Since_Epoch
     (Year  : Natural;
      Month : Positive;
      Day   : Positive)
      return Integer
     with Pre  => Year <= 9999 and then Month <= 12 and then Day <= 31,
          Post => Days_Since_Epoch'Result in -1_000_000 .. 3_000_000;
   --  The days from 1970-01-01 to Year-Month-Day, in the proleptic
   --  Gregorian calendar.

   -------------------
   -- Boolean_Value --
   -------------------

   function Boolean_Value
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
   begin
      return Data (Item.First) = 16#FF#;
   end Boolean_Value;

   ----------------------
   -- Days_Since_Epoch --
   ----------------------

   function Days_Since_Epoch
     (Year  : Natural;
      Month : Positive;
      Day   : Positive)
      return Integer
   is
      --  Howard Hinnant's days_from_civil, with the year moved on by one
      --  era of 400 years so that nothing is negative: years then start in
      --  March, so that the leap day is the last of its year.

      Y   : constant Natural := Year + 400 - (if Month <= 2 then 1 else 0);
      Era : constant Natural := Y / 400;
      YoE : constant Natural := Y - Era * 400;
      MP  : constant Natural := (Month + 9) mod 12;
      DoY : constant Natural := (153 * MP + 2) / 5 + Day - 1;
      DoE : constant Natural := YoE * 365 + YoE / 4 - YoE / 100 + DoY;
   begin
      return Era * 146_097 + DoE - 719_468 - 146_097;
   end Days_Since_Epoch;

   ------------
   -- Expect --
   ------------

   procedure Expect
     (Data   : Storage_Array;
      From   : Storage_Offset;
      Limit  : Storage_Offset;
      Kind   : Tag;
      Item   : out Element;
      Result : out Status)
   is
   begin
      Read (Data, From, Limit, Item, Result);
      if Result = Valid and then Item.Kind /= Kind then
         Result := Wrong_Tag;
      end if;
   end Expect;

   ------------------
   -- Is_Object_Id --
   ------------------

   function Is_Object_Id
     (Data : Storage_Array;
      Item : Element;
      Id   : Storage_Array)
      return Boolean
   is
   begin
      if Length (Item) /= Id'Length then
         return False;
      end if;

      for I in 0 .. Length (Item) - 1 loop
         pragma Loop_Invariant (I < Id'Length);
         if Data (Item.First + I) /= Id (Id'First + I) then
            return False;
         end if;
      end loop;

      return True;
   end Is_Object_Id;

   -------------------------
   -- Is_Positive_Integer --
   -------------------------

   function Is_Positive_Integer
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
   begin
      return Data (Item.First) < 16#80#
        and then (Data (Item.First) /= 0 or else Item.Last > Item.First);
   end Is_Positive_Integer;

   -------------------------
   -- Is_Valid_Bit_String --
   -------------------------

   function Is_Valid_Bit_String
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
      Unused : Storage_Element;
   begin
      if Item.Last < Item.First then
         return False;
      end if;

      Unused := Data (Item.First);

      if Unused > 7 then
         return False;
      elsif Item.Last = Item.First then
         return Unused = 0;
      else
         return (Data (Item.Last) and (2 ** Natural (Unused) - 1)) = 0;
      end if;
   end Is_Valid_Bit_String;

   ----------------------
   -- Is_Valid_Boolean --
   ----------------------

   function Is_Valid_Boolean
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
   begin
      return Item.Last = Item.First
        and then (Data (Item.First) = 0 or else Data (Item.First) = 16#FF#);
   end Is_Valid_Boolean;

   ----------------------
   -- Is_Valid_Integer --
   ----------------------

   function Is_Valid_Integer
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
   begin
      if Item.Last < Item.First then
         return False;
      elsif Item.Last = Item.First then
         return True;
      else
         return not (Data (Item.First) = 0
                       and then Data (Item.First + 1) < 16#80#)
           and then not (Data (Item.First) = 16#FF#
                           and then Data (Item.First + 1) >= 16#80#);
      end if;
   end Is_Valid_Integer;

   ------------------------
   -- Is_Valid_Object_Id --
   ------------------------

   function Is_Valid_Object_Id
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is
   begin
      if Item.Last < Item.First or else Data (Item.Last) >= 16#80# then
         return False;
      end if;

      for I in Item.First .. Item.Last loop
         if Data (I) = 16#80#
           and then (I = Item.First or else Data (I - 1) < 16#80#)
         then
            return False;
         end if;
      end loop;

      return True;
   end Is_Valid_Object_Id;

   ----------
   -- Read --
   ----------

   procedure Read
     (Data   : Storage_Array;
      From   : Storage_Offset;
      Limit  : Storage_Offset;
      Item   : out Element;
      Result : out Status)
   is
      Position : Storage_Offset;
      Octet    : Storage_Element;
      Kind     : Tag;
      Length   : Wide_Count;
      Count    : Storage_Offset;
   begin
      Item := (Kind => (Universal, False, 0), Start => From,
               First => 1, Last => 0);

      if From > Limit then
         Result := Truncated;
         return;
      end if;

      Octet := Data (From);
      Kind.Class := Tag_Class'Val (Natural (Octet / 64));
      Kind.Constructed := (Octet and 16#20#) /= 0;
      Position := From + 1;

      if (Octet and 16#1F#) /= 16#1F# then
         Kind.Number := Tag_Number (Octet and 16#1F#);
      else
         --  The long form: the number in base 128, most significant part
         --  first, the high bit set on every byte but the last.

         Kind.Number := 0;
         for Index in 1 .. 3 loop
            pragma Loop_Invariant (Position = From + Storage_Offset (Index));
            pragma Loop_Invariant
              (case Index is
                  when 1 => Kind.Number = 0,
                  when 2 => Kind.Number < 128,
                  when 3 => Kind.Number < 128 * 128);

            if Position > Limit then
               Result := Truncated;
               return;
            end if;

            Octet := Data (Position);
            Position := Position + 1;

            if Index = 1 and then Octet = 16#80# then
               Result := Not_DER;
               return;
            end if;

            Kind.Number := Kind.Number * 128 + Tag_Number (Octet and 16#7F#);

            exit when Octet < 16#80#;

            if Index = 3 then
               Result := Unsupported;
               return;
            end if;
         end loop;

         if Kind.Number < 31 then
            Result := Not_DER;
            return;
         end if;
      end if;

      if Position > Limit then
         Result := Truncated;
         return;
      end if;

      Octet := Data (Position);
      Position := Position + 1;

      if Octet < 16#80# then
         Length := Wide_Count (Octet);
      elsif Octet = 16#80# then
         Result := Not_DER;
         return;
      elsif Octet > 16#84# then
         Result := Unsupported;
         return;
      else
         Count := Storage_Offset (Octet - 16#80#);

         if Count > Limit - Position + 1 then
            Result := Truncated;
            return;
         end if;

         if Data (Position) = 0 then
            Result := Not_DER;
            return;
         end if;

         Length := 0;
         for I in 0 .. Count - 1 loop
            pragma Loop_Invariant
              (case I is
                  when 0 => Length = 0,
                  when 1 => Length < 2 ** 8,
                  when 2 => Length < 2 ** 16,
                  when 3 => Length < 2 ** 24,
                  when others => False);
            Length := Length * 256 + Wide_Count (Data (Position + I));
         end loop;

         if Length < 16#80# then
            Result := Not_DER;
            return;
         end if;

         Position := Position + Count;
      end if;

      if Length > Wide_Count (Limit - Position + 1) then
         Result := Truncated;
         return;
      end if;

      Item := (Kind => Kind, Start => From,
               First => Position,
               Last => Position + Storage_Offset (Length) - 1);
      Result := Valid;
   end Read;

   -------------------
   -- Small_Integer --
   -------------------

   procedure Small_Integer
     (Data  : Storage_Array;
      Item  : Element;
      Value : out Natural;
      Valid : out Boolean)
   is
      Count : Storage_Count;
      Total : Wide_Count := 0;
   begin
      Value := 0;
      Valid := False;

      if not Is_Valid_Integer (Data, Item)
        or else Data (Item.First) >= 16#80#
      then
         return;
      end if;

      Count := Length (Item);
      if Count > 4 or else (Count = 4 and then Data (Item.First) /= 0) then
         return;
      end if;

      for I in 0 .. Count - 1 loop
         pragma Loop_Invariant
           (case I is
               when 0 => Total = 0,
               when 1 => Total in 0 .. 2 ** 8 - 1,
               when 2 => Total in 0 .. 2 ** 16 - 1,
               when 3 => Total in 0 .. 2 ** 24 - 1,
               when others => False);
         Total := Total * 256 + Wide_Count (Data (Item.First + I));
      end loop;

      if Total < 2 ** 24 then
         Value := Natural (Total);
         Valid := True;
      end if;
   end Small_Integer;

   ----------------
   -- Time_Value --
   ----------------

   procedure Time_Value
     (Data  : Storage_Array;
      Item  : Element;
      Value : out Seconds;
      Valid : out Boolean)
   is
      Count    : constant Storage_Count := Length (Item);
      Position : Storage_Offset := Item.First;
      Year     : Natural;
      Month    : Natural;
      Day      : Natural;
      Hour     : Natural;
      Minute   : Natural;
      Second   : Natural;
   begin
      Value := 0;
      Valid := False;

      if not ((Item.Kind = UTC_Time_Tag and then Count = 13)
              or else (Item.Kind = Generalized_Time_Tag and then Count = 15))
      then
         return;
      end if;

      if Data (Item.Last) /= Character'Pos ('Z') then
         return;
      end if;

      for I in Item.First .. Item.Last - 1 loop
         if not Is_Digit (Data (I)) then
            return;
         end if;
         pragma Loop_Invariant
           (for all J in Item.First .. I => Is_Digit (Data (J)));
      end loop;

      if Item.Kind = UTC_Time_Tag then
         Year := Two_Digits (Data, Position);
         Year := (if Year < 50 then 2000 + Year else 1900 + Year);
         Position := Position + 2;
      else
         Year := Two_Digits (Data, Position) * 100
           + Two_Digits (Data, Position + 2);
         Position := Position + 4;
      end if;

      Month := Two_Digits (Data, Position);
      Day := Two_Digits (Data, Position + 2);
      Hour := Two_Digits (Data, Position + 4);
      Minute := Two_Digits (Data, Position + 6);
      Second := Two_Digits (Data, Position + 8);

      if Month not in 1 .. 12
        or else Day < 1
        or else Day > Days_In_Month (Year, Month)
        or else Hour > 23
        or else Minute > 59
        or else Second > 59
      then
         return;
      end if;

      Value := Seconds (Days_Since_Epoch (Year, Month, Day)) * 86_400
        + Seconds (Hour * 3_600 + Minute * 60 + Second);
      Valid := True;
   end Time_Value;

   -----------------
   -- Unused_Bits --
   -----------------

   function Unused_Bits
     (Data : Storage_Array;
      Item : Element)
      return Natural
   is
   begin
      return Natural (Data (Item.First));
   end Unused_Bits;

end Rose.DER;
