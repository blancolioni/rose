package body Z_Machine.Text is

   use Z_Machine.Memory;

   subtype Z_Character is Natural range 0 .. 31;

   type Alphabet_Number is range 0 .. 2;

   subtype Alphabet_Text is String (1 .. 26);

   Alphabets : constant array (Alphabet_Number) of Alphabet_Text :=
                 ("abcdefghijklmnopqrstuvwxyz",
                  "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
                  "  0123456789.,!?_#'""/\-:()");
   --  Z-characters 6 .. 31 in each alphabet (standard, section 3.5.3).
   --  In alphabet 2, 6 starts a ZSCII escape and 7 is a new line, so
   --  their places hold spaces that are never used.

   procedure Decode_String
     (Story         : Story_Memory;
      Start         : Address;
      Put           : not null access procedure (Code : ZSCII);
      Abbreviations : Boolean;
      Next          : out Address);
   --  Decode the string at Start. Abbreviations is False inside an
   --  abbreviation, which can't use another.

   ------------
   -- Decode --
   ------------

   procedure Decode
     (Story : Story_Memory;
      Start : Address;
      Put   : not null access procedure (Code : ZSCII);
      Next  : out Address)
   is
   begin
      Decode_String (Story, Start, Put, True, Next);
   end Decode;

   -------------------
   -- Decode_String --
   -------------------

   procedure Decode_String
     (Story         : Story_Memory;
      Start         : Address;
      Put           : not null access procedure (Code : ZSCII);
      Abbreviations : Boolean;
      Next          : out Address)
   is
      type Escape_State is (None, High_Next, Low_Next);

      Current     : Address := Start;
      Shift       : Alphabet_Number := 0;
      Abbreviated : Natural range 0 .. 3 := 0;
      Escape      : Escape_State := None;
      High        : Z_Character := 0;
      Data        : Word;

      procedure Handle (Z : Z_Character);
      --  Handle the next Z-character, Z.

      ------------
      -- Handle --
      ------------

      procedure Handle (Z : Z_Character) is
      begin
         if Escape = High_Next then
            High := Z;
            Escape := Low_Next;
         elsif Escape = Low_Next then
            Put (High * 32 + Z);
            Escape := None;
         elsif Abbreviated /= 0 then
            declare
               Table : constant Address :=
                         Address (Get_Word (Story, Header_Abbreviations));
               Index : constant Address :=
                         Address (32 * (Abbreviated - 1) + Z);
               Found : constant Address :=
                         2 * Address (Get_Word (Story, Table + 2 * Index));
               After : Address;
            begin
               Decode_String (Story, Found, Put, False, After);
            end;
            Abbreviated := 0;
         elsif Z = 0 then
            Put (32);
            Shift := 0;
         elsif Z in 1 .. 3 then
            if not Abbreviations then
               raise Machine_Error with
                 "an abbreviation inside an abbreviation, in the string at "
                 & Hex (Natural (Start));
            end if;
            Abbreviated := Z;
            Shift := 0;
         elsif Z = 4 then
            Shift := 1;
         elsif Z = 5 then
            Shift := 2;
         else
            if Shift = 2 and then Z = 6 then
               Escape := High_Next;
            elsif Shift = 2 and then Z = 7 then
               Put (13);
            else
               Put (Character'Pos (Alphabets (Shift) (Z - 5)));
            end if;
            Shift := 0;
         end if;
      end Handle;

   begin
      loop
         Data := Get_Word (Story, Current);
         Current := Current + 2;
         Handle (Natural (Data / 1024 mod 32));
         Handle (Natural (Data / 32 mod 32));
         Handle (Natural (Data mod 32));
         exit when Data >= 16#8000#;
      end loop;
      Next := Current;
   end Decode_String;

   ------------
   -- Encode --
   ------------

   function Encode (Text : String) return Encoded_Word is
      Z     : array (1 .. 6) of Z_Character := (others => 5);
      Count : Natural := 0;

      procedure Add (Value : Z_Character);
      --  Add Value to Z, if there is room.

      ---------
      -- Add --
      ---------

      procedure Add (Value : Z_Character) is
      begin
         if Count < Z'Last then
            Count := Count + 1;
            Z (Count) := Value;
         end if;
      end Add;

   begin
      for Ch of Text loop
         exit when Count = Z'Last;
         declare
            Found : Natural := 0;
         begin
            for I in Alphabet_Text'Range loop
               if Alphabets (0) (I) = Ch then
                  Found := I;
                  exit;
               end if;
            end loop;

            if Found /= 0 then
               Add (Found + 5);
            else
               for I in 3 .. Alphabet_Text'Last loop
                  if Alphabets (2) (I) = Ch then
                     Found := I;
                     exit;
                  end if;
               end loop;

               if Found /= 0 then
                  Add (5);
                  Add (Found + 5);
               else
                  Add (5);
                  Add (6);
                  Add (Character'Pos (Ch) / 32);
                  Add (Character'Pos (Ch) mod 32);
               end if;
            end if;
         end;
      end loop;

      return (Word (Z (1)) * 1024 + Word (Z (2)) * 32 + Word (Z (3)),
              16#8000# + Word (Z (4)) * 1024 + Word (Z (5)) * 32
              + Word (Z (6)));
   end Encode;

end Z_Machine.Text;
