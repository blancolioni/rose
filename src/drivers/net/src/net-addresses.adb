package body Net.Addresses is

   Hex_Digits : constant String := "0123456789abcdef";

   function Decimal (Value : Natural) return String;
   --  Value in decimal, with no leading blank.

   -------------
   -- Decimal --
   -------------

   function Decimal (Value : Natural) return String is
   begin
      if Value < 10 then
         return (1 => Character'Val (Character'Pos ('0') + Value));
      else
         return Decimal (Value / 10) & Decimal (Value mod 10);
      end if;
   end Decimal;

   -----------
   -- Image --
   -----------

   function Image (Address : IPv4_Address) return String is
   begin
      return Decimal (Natural (Address / 2 ** 24))
        & "." & Decimal (Natural (Address / 2 ** 16 mod 256))
        & "." & Decimal (Natural (Address / 2 ** 8 mod 256))
        & "." & Decimal (Natural (Address mod 256));
   end Image;

   -----------
   -- Image --
   -----------

   function Image (Address : MAC_Address) return String is
      Result : String (1 .. 17) := (others => ':');
   begin
      for I in 0 .. 5 loop
         declare
            Byte : constant Natural :=
              Natural (Address / 2 ** (40 - 8 * I) mod 256);
         begin
            Result (3 * I + 1) := Hex_Digits (Byte / 16 + 1);
            Result (3 * I + 2) := Hex_Digits (Byte mod 16 + 1);
         end;
      end loop;
      return Result;
   end Image;

   ----------
   -- Mask --
   ----------

   function Mask (Length : Prefix_Length) return IPv4_Address is
   begin
      if Length = 0 then
         return 0;
      else
         return not (2 ** (32 - Length) - 1);
      end if;
   end Mask;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Text    : String;
      Address : out IPv4_Address;
      Valid   : out Boolean)
   is
      Position : Natural := Text'First;
      Result   : IPv4_Address := 0;
   begin
      Address := 0;
      Valid := False;

      for Part in 1 .. 4 loop
         if Part > 1 then
            if Position > Text'Last or else Text (Position) /= '.' then
               return;
            end if;
            Position := Position + 1;
         end if;

         declare
            Start : constant Natural := Position;
            Value : Natural := 0;
         begin
            while Position <= Text'Last
              and then Text (Position) in '0' .. '9'
              and then Position - Start < 3
            loop
               Value := Value * 10
                 + (Character'Pos (Text (Position)) - Character'Pos ('0'));
               Position := Position + 1;
            end loop;

            if Position = Start
              or else Value > 255
              or else (Text (Start) = '0' and then Position - Start > 1)
            then
               return;
            end if;

            Result := Result * 256 + IPv4_Address (Value);
         end;
      end loop;

      if Position <= Text'Last then
         return;
      end if;

      Address := Result;
      Valid := True;
   end Parse;

   ---------------
   -- Prefix_Of --
   ---------------

   procedure Prefix_Of
     (Net_Mask : IPv4_Address;
      Length   : out Prefix_Length;
      Valid    : out Boolean)
   is
   begin
      for L in Prefix_Length loop
         if Mask (L) = Net_Mask then
            Length := L;
            Valid := True;
            return;
         end if;
      end loop;
      Length := 0;
      Valid := False;
   end Prefix_Of;

end Net.Addresses;
