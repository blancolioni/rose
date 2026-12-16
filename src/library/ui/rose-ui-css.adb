with Ada.Characters.Handling;
with Ada.Strings.Fixed;

package body Rose.UI.Css is

   function Decimal (Amount : Hundredths) return String;
   --  Amount / 100 in decimal, with no trailing zeros: "1.5", "-2", "0".

   function Hex (Channel : Colour_Channel) return String;
   --  Channel as two lower-case hexadecimal digits.

   function Hyphenated (Name : String) return String;
   --  Name, an Ada identifier, in lower case and with hyphens for
   --  underscores: "Margin_Top" is "margin-top".

   ---------
   -- "<" --
   ---------

   function "<" (Left, Right : Specificity) return Boolean is
   begin
      if Left.Ids /= Right.Ids then
         return Left.Ids < Right.Ids;
      elsif Left.Classes /= Right.Classes then
         return Left.Classes < Right.Classes;
      else
         return Left.Elements < Right.Elements;
      end if;
   end "<";

   -------------
   -- Decimal --
   -------------

   function Decimal (Amount : Hundredths) return String is
      Whole    : constant Hundredths := abs Amount / 100;
      Fraction : constant Hundredths := abs Amount mod 100;
      Sign     : constant String := (if Amount < 0 then "-" else "");
      Image    : constant String :=
        Ada.Strings.Fixed.Trim (Hundredths'Image (Whole), Ada.Strings.Left);
   begin
      if Fraction = 0 then
         return Sign & Image;
      elsif Fraction mod 10 = 0 then
         return Sign & Image & "."
           & Character'Val (Character'Pos ('0') + Natural (Fraction / 10));
      else
         return Sign & Image & "."
           & Character'Val (Character'Pos ('0') + Natural (Fraction / 10))
           & Character'Val (Character'Pos ('0') + Natural (Fraction mod 10));
      end if;
   end Decimal;

   ---------
   -- Hex --
   ---------

   function Hex (Channel : Colour_Channel) return String is
      Digit : constant String := "0123456789abcdef";
   begin
      return (Digit (Natural (Channel) / 16 + 1),
              Digit (Natural (Channel) mod 16 + 1));
   end Hex;

   ----------------
   -- Hyphenated --
   ----------------

   function Hyphenated (Name : String) return String is
      Result : String := Ada.Characters.Handling.To_Lower (Name);
   begin
      for Item of Result loop
         if Item = '_' then
            Item := '-';
         end if;
      end loop;
      return Result;
   end Hyphenated;

   -----------
   -- Image --
   -----------

   function Image (Item : Value) return String is
   begin
      case Item.Kind is
         when Length_Value =>
            return Decimal (Item.Amount) & "px";
         when Percentage_Value =>
            return Decimal (Item.Amount) & "%";
         when Number_Value =>
            return Decimal (Item.Amount);
         when Colour_Value =>
            if Item.Shade = Transparent then
               return "transparent";
            else
               return "#" & Hex (Item.Shade.Red) & Hex (Item.Shade.Green)
                 & Hex (Item.Shade.Blue);
            end if;
         when Keyword_Value =>
            return Keyword_Name (Item.Word);
      end case;
   end Image;

   -----------
   -- Image --
   -----------

   function Image (Item : Selector) return String is
      use Ada.Strings.Unbounded;
      Result : Unbounded_String;
   begin
      for Index in 1 .. Item.Last_Index loop
         declare
            Part : constant Compound_Selector := Item (Index);
         begin
            if Index > 1 then
               Append (Result, (if Part.Relation = Child then " > "
                                else " "));
            end if;

            if not Part.Any_Element then
               Append (Result, Rose.UI.Documents.Tag_Name (Part.Element));
            elsif Length (Part.Id) = 0 and then Part.Classes.Is_Empty
              and then Part.Pseudo = (Pseudo_Class => False)
            then
               Append (Result, "*");
            end if;

            if Length (Part.Id) > 0 then
               Append (Result, "#" & Part.Id);
            end if;

            for Class of Part.Classes loop
               Append (Result, "." & Class);
            end loop;

            for State in Pseudo_Class loop
               if Part.Pseudo (State) then
                  Append (Result,
                          ":" & Hyphenated (Pseudo_Class'Image (State)));
               end if;
            end loop;
         end;
      end loop;
      return To_String (Result);
   end Image;

   ------------------
   -- Keyword_Name --
   ------------------

   function Keyword_Name (Item : Keyword) return String is
   begin
      return Hyphenated (Keyword'Image (Item));
   end Keyword_Name;

   -------------------
   -- Property_Name --
   -------------------

   function Property_Name (Item : Property) return String is
   begin
      return Hyphenated (Property'Image (Item));
   end Property_Name;

   --------------------
   -- Specificity_Of --
   --------------------

   function Specificity_Of (Item : Selector) return Specificity is
      Result : Specificity;
   begin
      for Part of Item loop
         if Ada.Strings.Unbounded.Length (Part.Id) > 0 then
            Result.Ids := Result.Ids + 1;
         end if;

         Result.Classes := Result.Classes
           + Natural (Part.Classes.Length);

         for State in Pseudo_Class loop
            if Part.Pseudo (State) then
               Result.Classes := Result.Classes + 1;
            end if;
         end loop;

         if not Part.Any_Element then
            Result.Elements := Result.Elements + 1;
         end if;
      end loop;
      return Result;
   end Specificity_Of;

end Rose.UI.Css;
