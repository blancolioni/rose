with Ada.Strings.Unbounded;

with Rose.Lists.Json;

package body Rose.Lists.Values is

   use Ada.Strings.Unbounded;
   use Rose.Lists.Json;
   use type Interfaces.Unsigned_64;
   use type Interfaces.Integer_64;

   -------------------
   -- Literal_Image --
   -------------------

   function Literal_Image
     (Position : Natural;
      Literals : String)
      return String
   is
      First : Positive := Literals'First;
   begin
      for Skip in 1 .. Position loop
         while First <= Literals'Last and then Literals (First) /= ' ' loop
            First := First + 1;
         end loop;
         First := First + 1;
      end loop;

      for Last in First .. Literals'Last loop
         if Literals (Last) = ' ' then
            return String_Image (Literals (First .. Last - 1));
         end if;
      end loop;
      if First > Literals'Last then
         raise Format_Error with "no literal at that position";
      end if;
      return String_Image (Literals (First .. Literals'Last));
   end Literal_Image;

   ----------------------
   -- Literal_Position --
   ----------------------

   function Literal_Position
     (Text     : String;
      Literals : String)
      return Natural
   is
      Literal  : String := String_Value (Text);
      First    : Positive := Literals'First;
      Position : Natural := 0;
   begin
      for Ch of Literal loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;

      for Last in Literals'Range loop
         if Last = Literals'Last or else Literals (Last + 1) = ' ' then
            if Literals (First .. Last) = Literal then
               return Position;
            end if;
            Position := Position + 1;
            First := Last + 2;
         end if;
      end loop;
      raise Format_Error with "no literal " & Literal;
   end Literal_Position;

   ------------------
   -- Signed_Image --
   ------------------

   function Signed_Image (Item : Interfaces.Integer_64) return String is
   begin
      if Item >= 0 then
         return Unsigned_Text (Interfaces.Unsigned_64 (Item));
      else
         return "-" & Unsigned_Text (Interfaces.Unsigned_64 (-(Item + 1)) + 1);
      end if;
   end Signed_Image;

   ------------------
   -- Signed_Value --
   ------------------

   function Signed_Value (Text : String) return Interfaces.Integer_64 is
      S        : Scanner (Text'Length);
      Negative : Boolean;
      Value    : Unsigned_64;
   begin
      S.Text := Text;
      Parse_Number (S, Negative, Value);
      Finish (S);
      if Negative then
         if Value > 16#8000_0000_0000_0000# then
            raise Format_Error with "a number out of range";
         elsif Value = 16#8000_0000_0000_0000# then
            return Interfaces.Integer_64'First;
         else
            return -Interfaces.Integer_64 (Value);
         end if;
      elsif Value > 16#7FFF_FFFF_FFFF_FFFF# then
         raise Format_Error with "a number out of range";
      else
         return Interfaces.Integer_64 (Value);
      end if;
   end Signed_Value;

   ------------------
   -- String_Image --
   ------------------

   function String_Image (Item : String) return String is
      Result : Unbounded_String;
   begin
      Append_String (Result, Item);
      return To_String (Result);
   end String_Image;

   ------------------
   -- String_Value --
   ------------------

   function String_Value (Text : String) return String is
      S : Scanner (Text'Length);
   begin
      S.Text := Text;
      declare
         Result : constant String := Parse_String (S);
      begin
         Finish (S);
         return Result;
      end;
   end String_Value;

   --------------------
   -- Unsigned_Image --
   --------------------

   function Unsigned_Image (Item : Interfaces.Unsigned_64) return String
   is (Unsigned_Text (Item));

   --------------------
   -- Unsigned_Value --
   --------------------

   function Unsigned_Value (Text : String) return Interfaces.Unsigned_64 is
      S        : Scanner (Text'Length);
      Negative : Boolean;
      Value    : Unsigned_64;
   begin
      S.Text := Text;
      Parse_Number (S, Negative, Value);
      Finish (S);
      if Negative and then Value /= 0 then
         raise Format_Error with "a negative number";
      end if;
      return Value;
   end Unsigned_Value;

end Rose.Lists.Values;
