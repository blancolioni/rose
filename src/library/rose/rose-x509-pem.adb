package body Rose.X509.PEM
  with SPARK_Mode
is

   Begin_Line : constant String (1 .. 27) := "-----BEGIN CERTIFICATE-----";
   End_Line   : constant String (1 .. 25) := "-----END CERTIFICATE-----";

   No_Sextet : constant := 64;

   subtype Sextet_Value is Natural range 0 .. No_Sextet;

   function Is_Space (Octet : Storage_Element) return Boolean
   is (Octet in 9 | 10 | 13 | 32);

   function Sextet (Octet : Storage_Element) return Sextet_Value
   is (case Octet is
          when 65 .. 90  => Natural (Octet) - 65,
          when 97 .. 122 => Natural (Octet) - 97 + 26,
          when 48 .. 57  => Natural (Octet) - 48 + 52,
          when 43        => 62,
          when 47        => 63,
          when others    => No_Sextet);
   --  The value of a base 64 digit, or No_Sextet if Octet isn't one.

   function Starts_Line
     (Text     : Storage_Array;
      At_Index : Storage_Offset)
      return Boolean
   is (At_Index = Text'First or else Text (At_Index - 1) = 10)
     with Pre => At_Index >= Text'First and then At_Index <= Text'Last;

   function Matches
     (Text     : Storage_Array;
      At_Index : Storage_Offset;
      Pattern  : String)
      return Boolean
     with Pre  => Fits (Text)
                    and then At_Index >= Text'First
                    and then At_Index <= Text'Last + 1
                    and then Pattern'First = 1
                    and then Pattern'Last in 1 .. 64,
          Post => (if Matches'Result
                   then At_Index + Pattern'Length - 1 <= Text'Last);
   --  True if Pattern's characters are the bytes of Text at At_Index.

   -------------
   -- Matches --
   -------------

   function Matches
     (Text     : Storage_Array;
      At_Index : Storage_Offset;
      Pattern  : String)
      return Boolean
   is
   begin
      if At_Index > Text'Last - Storage_Offset (Pattern'Last) + 1 then
         return False;
      end if;

      for I in Pattern'Range loop
         if Text (At_Index + Storage_Offset (I - 1))
           /= Character'Pos (Pattern (I))
         then
            return False;
         end if;
      end loop;

      return True;
   end Matches;

   ----------------------
   -- Next_Certificate --
   ----------------------

   procedure Next_Certificate
     (Text   : Storage_Array;
      Next   : in out Storage_Offset;
      Into   : out Storage_Array;
      Last   : out Storage_Offset;
      Result : out Status)
   is
      Position : Storage_Offset := Next;
      Started  : Boolean := False;
      Ended    : Boolean := False;
      Bad      : Boolean := False;
      Overflow : Boolean := False;
      Value    : Natural := 0;
      Count    : Natural := 0;
      Padding  : Natural range 0 .. 2 := 0;
   begin
      Into := (others => 0);
      Last := Into'First - 1;

      while Position <= Text'Last loop
         pragma Loop_Invariant
           (Position >= Next and then Position <= Text'Last);

         if Starts_Line (Text, Position)
           and then Matches (Text, Position, Begin_Line)
         then
            Started := True;
            exit;
         end if;
         Position := Position + 1;
      end loop;

      if not Started then
         Next := Text'Last + 1;
         Result := End_Of_Text;
         return;
      end if;

      Position := Position + Begin_Line'Length;

      --  The rest of the BEGIN line is blank.

      while Position <= Text'Last and then Text (Position) /= 10 loop
         pragma Loop_Invariant
           (Position >= Next and then Position <= Text'Last);

         if not Is_Space (Text (Position)) then
            Bad := True;
         end if;
         Position := Position + 1;
      end loop;

      while Position <= Text'Last loop
         pragma Loop_Invariant
           (Position >= Next and then Position <= Text'Last);
         pragma Loop_Invariant
           (Count <= 3
              and then (if Count in 1 .. 2 then Padding = 0)
              and then (if Count = 3 then Padding <= 1));
         pragma Loop_Invariant
           (case Count is
               when 0 => Value = 0,
               when 1 => Value < 2 ** 6,
               when 2 => Value < 2 ** 12,
               when 3 => Value < 2 ** 18,
               when others => False);
         pragma Loop_Invariant
           (Last >= Into'First - 1 and then Last <= Into'Last);

         declare
            Octet : constant Storage_Element := Text (Position);
            Digit : constant Sextet_Value := Sextet (Octet);
         begin
            if Octet = Character'Pos ('-') then
               if Starts_Line (Text, Position)
                 and then Matches (Text, Position, End_Line)
               then
                  Ended := True;
                  Position := Position + End_Line'Length;
                  exit;
               elsif Starts_Line (Text, Position)
                 and then Matches (Text, Position, Begin_Line)
               then
                  --  The next block starts before this one has ended: this
                  --  one is unterminated, and the next call reads the
                  --  other (#2343).

                  exit;
               end if;
               Bad := True;

            elsif Is_Space (Octet) or else Overflow then
               --  Once the bytes don't fit, the rest of the block is only
               --  looked through for its END line, so that it is reported
               --  as too large, whatever follows (#2343).

               null;

            elsif Octet = Character'Pos ('=') or else Digit < No_Sextet then
               if Octet = Character'Pos ('=') then
                  --  Padding ends the last group of four, which has at
                  --  least two digits.

                  if Count < 2 then
                     Bad := True;
                  else
                     Padding := Padding + 1;
                  end if;
               elsif Padding > 0 then
                  Bad := True;
               end if;

               if not Bad then
                  Value := Value * 64
                    + (if Octet = Character'Pos ('=') then 0 else Digit);
                  Count := Count + 1;
               end if;

               if not Bad and then Count = 4 then
                  --  Three bytes, less one for each padding digit, whose
                  --  bits must be zero.

                  declare
                     Bytes : constant Natural := 3 - Padding;
                  begin
                     if Value mod 2 ** (8 * Padding) /= 0 then
                        Bad := True;
                     elsif Storage_Offset (Bytes) > Into'Last - Last then
                        Overflow := True;
                     else
                        for I in 1 .. Bytes loop
                           pragma Loop_Invariant
                             (Last >= Into'First - 1
                                and then Into'Last - Last
                                           >= Storage_Offset (Bytes - I + 1));
                           Last := Last + 1;
                           Into (Last) :=
                             Storage_Element
                               (Value / 2 ** (8 * (3 - I)) mod 256);
                        end loop;
                     end if;
                  end;
                  Value := 0;
                  Count := 0;
               end if;

            else
               Bad := True;
            end if;
         end;

         if Bad or else Overflow then
            --  Keep looking for the END line, but decode nothing more.

            Value := 0;
            Count := 0;
         end if;

         Position := Position + 1;
      end loop;

      Next := Position;

      if not Ended then
         Last := Into'First - 1;
         Result := Unterminated;
      elsif Overflow then
         Last := Into'First - 1;
         Result := Too_Large;
      elsif Bad or else Count /= 0 or else Last < Into'First then
         Last := Into'First - 1;
         Result := Bad_Base64;
      else
         Result := Found;
      end if;
   end Next_Certificate;

end Rose.X509.PEM;
