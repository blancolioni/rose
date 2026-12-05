with Rose.Lists;
with Rose.Lists.Values;

package body Rose.Configuration_Text is

   use type Interfaces.Unsigned_32;

   Line_Feed       : constant Character := Character'Val (10);
   Carriage_Return : constant Character := Character'Val (13);

   function Is_Dot_Name (Name : String) return Boolean
   is (Name = "." or else Name = "..");

   function To_Lower (Ch : Character) return Character
   is (if Ch in 'A' .. 'Z'
       then Character'Val (Character'Pos (Ch) + 32)
       else Ch);

   function Same_Word
     (Text : String;
      Word : String)
      return Boolean;
   --  Whether Text is Word, which is in lower case, in any case.

   -------------------
   -- Boolean_Value --
   -------------------

   function Boolean_Value (Text : String) return Boolean is
   begin
      if Same_Word (Text, "true") then
         return True;
      elsif Same_Word (Text, "false") then
         return False;
      else
         raise Format_Error with "not true or false: " & Text;
      end if;
   end Boolean_Value;

   ------------------
   -- Choice_Value --
   ------------------

   function Choice_Value
     (Text    : String;
      Choices : String)
      return Positive
   is
      Position : Positive := 1;
      First    : Positive := Choices'First;
   begin
      for Last in Choices'Range loop
         if Last = Choices'Last or else Choices (Last + 1) = ' ' then
            if Same_Word (Text, Choices (First .. Last)) then
               return Position;
            end if;
            Position := Position + 1;
            First := Last + 2;
         end if;
      end loop;
      raise Format_Error with "not one of " & Choices & ": " & Text;
   end Choice_Value;

   ------------------
   -- Colour_Value --
   ------------------

   function Colour_Value (Text : String) return Colour is
      Result : Interfaces.Unsigned_32 := 0;
   begin
      if Text'Length /= 7 or else Text (Text'First) /= '#' then
         raise Format_Error with "not a colour #rrggbb: " & Text;
      end if;

      for Ch of Text (Text'First + 1 .. Text'Last) loop
         declare
            Digit : Interfaces.Unsigned_32;
         begin
            case To_Lower (Ch) is
               when '0' .. '9' =>
                  Digit := Character'Pos (Ch) - Character'Pos ('0');
               when 'a' .. 'f' =>
                  Digit := Character'Pos (To_Lower (Ch))
                    - Character'Pos ('a') + 10;
               when others =>
                  raise Format_Error with "not a colour #rrggbb: " & Text;
            end case;
            Result := Result * 16 + Digit;
         end;
      end loop;

      return Result;
   end Colour_Value;

   -------------------
   -- Integer_Value --
   -------------------

   function Integer_Value (Text : String) return Interfaces.Integer_64 is
   begin
      if Text'Length = 0
        or else Text (Text'First) = ' '
        or else Text (Text'Last) = ' '
      then
         raise Format_Error with "not a decimal number: " & Text;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' and then Ch /= '-' then
            raise Format_Error with "not a decimal number: " & Text;
         end if;
      end loop;

      return Rose.Lists.Values.Signed_Value (Text);

   exception
      when Rose.Lists.Format_Error =>
         raise Format_Error with "not a decimal number: " & Text;
   end Integer_Value;

   -------------------
   -- Is_Valid_Path --
   -------------------

   function Is_Valid_Path (Path : String) return Boolean is
      First : Positive := Path'First;
   begin
      if Path'Length = 0 or else Path (Path'First) = '/' then
         return False;
      end if;

      for Last in Path'Range loop
         if Last = Path'Last or else Path (Last + 1) = '/' then
            if Last < First or else Is_Dot_Name (Path (First .. Last)) then
               return False;
            end if;
            First := Last + 2;
         end if;
      end loop;

      return Path (Path'Last) /= '/';
   end Is_Valid_Path;

   ---------------
   -- Leaf_Text --
   ---------------

   function Leaf_Text (Raw : String) return String is
      Last : Natural := Raw'Last;
   begin
      if Last >= Raw'First and then Raw (Last) = Line_Feed then
         Last := Last - 1;
         if Last >= Raw'First and then Raw (Last) = Carriage_Return then
            Last := Last - 1;
         end if;
      end if;

      if Last - Raw'First + 1 > Max_Leaf_Length then
         raise Format_Error with "a leaf longer than one line can hold";
      end if;

      for Ch of Raw (Raw'First .. Last) loop
         if Ch = Line_Feed or else Ch = Carriage_Return then
            raise Format_Error with "a leaf of more than one line";
         end if;
      end loop;

      return Raw (Raw'First .. Last);
   end Leaf_Text;

   ---------------
   -- Same_Word --
   ---------------

   function Same_Word
     (Text : String;
      Word : String)
      return Boolean
   is
   begin
      if Text'Length /= Word'Length then
         return False;
      end if;

      for I in 0 .. Text'Length - 1 loop
         if To_Lower (Text (Text'First + I)) /= Word (Word'First + I) then
            return False;
         end if;
      end loop;

      return True;
   end Same_Word;

   -------------
   -- Segment --
   -------------

   function Segment
     (Path  : String;
      Index : Positive)
      return String
   is
      Current : Positive := 1;
      First   : Positive := Path'First;
   begin
      for Last in Path'Range loop
         if Last = Path'Last or else Path (Last + 1) = '/' then
            if Current = Index then
               return Path (First .. Last);
            end if;
            Current := Current + 1;
            First := Last + 2;
         end if;
      end loop;
      raise Program_Error with "no segment" & Positive'Image (Index);
   end Segment;

   -------------------
   -- Segment_Count --
   -------------------

   function Segment_Count (Path : String) return Positive is
      Count : Positive := 1;
   begin
      for Ch of Path loop
         if Ch = '/' then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Segment_Count;

end Rose.Configuration_Text;
