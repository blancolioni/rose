with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Rose.UI.Documents;

package body Rose.UI.Css_Parser is

   use Rose.UI.Css;
   use Ada.Strings.Unbounded;

   type Unit_Kind is (No_Unit, Pixels, Percent, Other_Unit);

   type Keyword_Set is array (Keyword) of Boolean;

   type Side_Properties is array (1 .. 4) of Property;
   --  Top, right, bottom and left.

   Margins       : constant Side_Properties :=
     (Margin_Top, Margin_Right, Margin_Bottom, Margin_Left);
   Paddings      : constant Side_Properties :=
     (Padding_Top, Padding_Right, Padding_Bottom, Padding_Left);
   Border_Widths : constant Side_Properties :=
     (Border_Top_Width, Border_Right_Width, Border_Bottom_Width,
      Border_Left_Width);
   Border_Styles : constant Side_Properties :=
     (Border_Top_Style, Border_Right_Style, Border_Bottom_Style,
      Border_Left_Style);
   Border_Colours : constant Side_Properties :=
     (Border_Top_Color, Border_Right_Color, Border_Bottom_Color,
      Border_Left_Color);

   Medium_Border : constant Hundredths := 300;
   --  The width of a border that names none: CSS's medium, 3 pixels.

   function Lower (Text : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Is_Space (Item : Character) return Boolean
   is (Item in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF);

   function Is_Ident_Character (Item : Character) return Boolean
   is (Item in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_'
       or else Character'Pos (Item) >= 128);
   --  A character of a class's or an id's name, or of an element's.

   procedure Colour_Of
     (Text  : String;
      Found : out Boolean;
      Item  : out Value);
   --  Text as a colour: a name, transparent, currentcolor, #rgb, #rrggbb,
   --  or rgb(R, G, B).

   procedure Find_Keyword
     (Text  : String;
      Found : out Boolean;
      Word  : out Keyword);
   --  The keyword Text, in any case.

   function Lines_In
     (Text  : String;
      First : Positive;
      Last  : Natural)
      return Natural;
   --  The line feeds in Text (First .. Last).

   procedure Number_Of
     (Text   : String;
      Found  : out Boolean;
      Amount : out Hundredths;
      Unit   : out Unit_Kind);
   --  Text as a number, such as 12, -1.5, .5, with a unit: none, px, or %.
   --  Digits after the second decimal place are dropped.

   procedure Parse_Block
     (Text       : String;
      First      : Positive;
      Last       : Natural;
      First_Line : Positive;
      Source     : String;
      Warnings   : in out Warning_List;
      Into       : in out Declaration_List);
   --  The declarations in Text (First .. Last), which starts on
   --  First_Line, separated by semicolons.

   procedure Parse_Declaration
     (Name_Text  : String;
      Value_Text : String;
      Line       : Positive;
      Source     : String;
      Warnings   : in out Warning_List;
      Into       : in out Declaration_List);
   --  One declaration, "NAME_TEXT: VALUE_TEXT", expanded into longhands.

   procedure Parse_Selector
     (Text    : String;
      Result  : out Selector;
      Problem : out Unbounded_String);
   --  One complex selector. Problem is what is wrong, or empty.

   procedure Parse_Single
     (Name  : Property;
      Text  : String;
      Found : out Boolean;
      Item  : out Value);
   --  Text as a value of the longhand Name.

   function Split (Text : String) return String_Vectors.Vector;
   --  The components of a value, separated by white space, with what is
   --  in parentheses kept together: "1px solid rgb(1, 2, 3)" is three.

   function Strip_Comments
     (Text       : String;
      Source     : String;
      First_Line : Positive;
      Warnings   : in out Warning_List)
      return String;
   --  Text with each comment's characters, but its line feeds, made
   --  spaces, so that the lines stay where they are.

   function Trim (Text : String) return String;
   --  Text without white space at either end.

   ---------------
   -- Colour_Of --
   ---------------

   procedure Colour_Of
     (Text  : String;
      Found : out Boolean;
      Item  : out Value)
   is
      Name : constant String := Lower (Text);

      function Hex_Digit (Digit : Character) return Integer
      is (case Digit is
             when '0' .. '9' => Character'Pos (Digit) - Character'Pos ('0'),
             when 'a' .. 'f' =>
                Character'Pos (Digit) - Character'Pos ('a') + 10,
             when others     => -1);

      procedure Set (Red, Green, Blue : Natural);
      --  Found, and Item is the colour.

      ---------
      -- Set --
      ---------

      procedure Set (Red, Green, Blue : Natural) is
      begin
         Found := True;
         Item := (Kind  => Colour_Value,
                  Shade => (Colour_Channel (Red), Colour_Channel (Green),
                            Colour_Channel (Blue), 255));
      end Set;

   begin
      Found := False;
      Item := (Kind => Keyword_Value, Word => Currentcolor);

      if Name = "transparent" then
         Found := True;
         Item := (Kind => Colour_Value, Shade => Transparent);
      elsif Name = "currentcolor" then
         Found := True;
      elsif Name = "black" then
         Set (0, 0, 0);
      elsif Name = "silver" then
         Set (192, 192, 192);
      elsif Name = "gray" then
         Set (128, 128, 128);
      elsif Name = "white" then
         Set (255, 255, 255);
      elsif Name = "maroon" then
         Set (128, 0, 0);
      elsif Name = "red" then
         Set (255, 0, 0);
      elsif Name = "purple" then
         Set (128, 0, 128);
      elsif Name = "fuchsia" then
         Set (255, 0, 255);
      elsif Name = "green" then
         Set (0, 128, 0);
      elsif Name = "lime" then
         Set (0, 255, 0);
      elsif Name = "olive" then
         Set (128, 128, 0);
      elsif Name = "yellow" then
         Set (255, 255, 0);
      elsif Name = "navy" then
         Set (0, 0, 128);
      elsif Name = "blue" then
         Set (0, 0, 255);
      elsif Name = "teal" then
         Set (0, 128, 128);
      elsif Name = "aqua" then
         Set (0, 255, 255);

      elsif Name'Length in 4 | 7 and then Name (Name'First) = '#' then
         declare
            Hex : constant String := Name (Name'First + 1 .. Name'Last);
         begin
            if (for some C of Hex => Hex_Digit (C) < 0) then
               return;
            elsif Hex'Length = 3 then
               Set (Hex_Digit (Hex (Hex'First)) * 17,
                    Hex_Digit (Hex (Hex'First + 1)) * 17,
                    Hex_Digit (Hex (Hex'First + 2)) * 17);
            else
               Set (Hex_Digit (Hex (Hex'First)) * 16
                      + Hex_Digit (Hex (Hex'First + 1)),
                    Hex_Digit (Hex (Hex'First + 2)) * 16
                      + Hex_Digit (Hex (Hex'First + 3)),
                    Hex_Digit (Hex (Hex'First + 4)) * 16
                      + Hex_Digit (Hex (Hex'First + 5)));
            end if;
         end;

      elsif Name'Length > 5
        and then Name (Name'First .. Name'First + 3) = "rgb("
        and then Name (Name'Last) = ')'
      then
         declare
            Inner    : String := Name (Name'First + 4 .. Name'Last - 1);
            Channels : array (1 .. 3) of Natural := (others => 0);
            Count    : Natural := 0;
         begin
            for C of Inner loop
               if C = ',' then
                  C := ' ';
               end if;
            end loop;

            for Part of Split (Inner) loop
               Count := Count + 1;
               if Count > 3
                 or else Part'Length > 3
                 or else (for some C of Part => C not in '0' .. '9')
               then
                  return;
               end if;
               Channels (Count) := Natural'Value (Part);
               if Channels (Count) > 255 then
                  return;
               end if;
            end loop;

            if Count = 3 then
               Set (Channels (1), Channels (2), Channels (3));
            end if;
         end;
      end if;
   end Colour_Of;

   ------------------
   -- Find_Keyword --
   ------------------

   procedure Find_Keyword
     (Text  : String;
      Found : out Boolean;
      Word  : out Keyword)
   is
      Name : constant String := Lower (Text);
   begin
      for Item in Keyword loop
         if Keyword_Name (Item) = Name then
            Found := True;
            Word := Item;
            return;
         end if;
      end loop;
      Found := False;
      Word := Keyword'First;
   end Find_Keyword;

   --------------
   -- Lines_In --
   --------------

   function Lines_In
     (Text  : String;
      First : Positive;
      Last  : Natural)
      return Natural
   is
   begin
      if Last < First then
         return 0;
      else
         return Ada.Strings.Fixed.Count (Text (First .. Last),
                                         (1 => ASCII.LF));
      end if;
   end Lines_In;

   ---------------
   -- Number_Of --
   ---------------

   procedure Number_Of
     (Text   : String;
      Found  : out Boolean;
      Amount : out Hundredths;
      Unit   : out Unit_Kind)
   is
      Index     : Positive := Text'First;
      Negative  : Boolean := False;
      Whole     : Hundredths := 0;
      Fraction  : Hundredths := 0;
      Places    : Natural := 0;
      Digits_In : Natural := 0;
   begin
      Found := False;
      Amount := 0;
      Unit := Other_Unit;

      if Text'Length = 0 then
         return;
      end if;

      if Text (Index) in '+' | '-' then
         Negative := Text (Index) = '-';
         Index := Index + 1;
      end if;

      while Index <= Text'Last and then Text (Index) in '0' .. '9' loop
         Digits_In := Digits_In + 1;
         if Digits_In > 7 then
            return;
         end if;
         Whole := Whole * 10
           + Hundredths (Character'Pos (Text (Index))
                         - Character'Pos ('0'));
         Index := Index + 1;
      end loop;

      if Index <= Text'Last and then Text (Index) = '.' then
         Index := Index + 1;
         while Index <= Text'Last and then Text (Index) in '0' .. '9' loop
            Digits_In := Digits_In + 1;
            Places := Places + 1;
            if Places <= 2 then
               Fraction := Fraction * 10
                 + Hundredths (Character'Pos (Text (Index))
                               - Character'Pos ('0'));
            end if;
            Index := Index + 1;
         end loop;
         if Places = 0 then
            return;
         end if;
      end if;

      if Digits_In = 0 then
         return;
      end if;

      if Places = 1 then
         Fraction := Fraction * 10;
      end if;

      Amount := Whole * 100 + Fraction;
      if Negative then
         Amount := -Amount;
      end if;

      declare
         Rest : constant String := Lower (Text (Index .. Text'Last));
      begin
         Unit := (if Rest = "" then No_Unit
                  elsif Rest = "px" then Pixels
                  elsif Rest = "%" then Percent
                  else Other_Unit);
      end;

      Found := True;
   end Number_Of;

   -----------------
   -- Parse_Block --
   -----------------

   procedure Parse_Block
     (Text       : String;
      First      : Positive;
      Last       : Natural;
      First_Line : Positive;
      Source     : String;
      Warnings   : in out Warning_List;
      Into       : in out Declaration_List)
   is
      Start  : Positive := First;
      Index  : Positive := First;
      Depth  : Natural := 0;
      Quote  : Character := ASCII.NUL;

      procedure Read_Declaration (Stop : Natural);
      --  The declaration Text (Start .. Stop).

      ----------------------
      -- Read_Declaration --
      ----------------------

      procedure Read_Declaration (Stop : Natural) is
         Item : constant String := Text (Start .. Stop);
      begin
         if Trim (Item) = "" then
            return;
         end if;

         declare
            Leading : Natural := 0;
            Colon   : Natural := 0;
         begin
            while Is_Space (Item (Item'First + Leading)) loop
               Leading := Leading + 1;
            end loop;

            declare
               Line : constant Positive :=
                 First_Line + Lines_In (Text, First,
                                        Item'First + Leading - 1);
            begin
               for I in Item'Range loop
                  if Item (I) = ':' then
                     Colon := I;
                     exit;
                  end if;
               end loop;

               if Colon = 0 then
                  Add (Warnings, Source, Line,
                       """" & Trim (Item) & """ is no declaration: write "
                       & "property: value");
               else
                  Parse_Declaration
                    (Item (Item'First .. Colon - 1),
                     Item (Colon + 1 .. Item'Last),
                     Line, Source, Warnings, Into);
               end if;
            end;
         end;
      end Read_Declaration;

   begin
      while Index <= Last loop
         declare
            Item : constant Character := Text (Index);
         begin
            if Quote /= ASCII.NUL then
               if Item = Quote then
                  Quote := ASCII.NUL;
               end if;
            elsif Item in '"' | ''' then
               Quote := Item;
            elsif Item = '(' then
               Depth := Depth + 1;
            elsif Item = ')' and then Depth > 0 then
               Depth := Depth - 1;
            elsif Item = ';' and then Depth = 0 then
               Read_Declaration (Index - 1);
               Start := Index + 1;
            end if;
         end;
         Index := Index + 1;
      end loop;

      if Start <= Last then
         Read_Declaration (Last);
      end if;
   end Parse_Block;

   -----------------------
   -- Parse_Declaration --
   -----------------------

   procedure Parse_Declaration
     (Name_Text  : String;
      Value_Text : String;
      Line       : Positive;
      Source     : String;
      Warnings   : in out Warning_List;
      Into       : in out Declaration_List)
   is
      Name  : constant String := Lower (Trim (Name_Text));
      Raw   : constant String := Trim (Value_Text);
      Parts : constant String_Vectors.Vector := Split (Raw);
      Count : constant Natural := Natural (Parts.Length);

      procedure Add (Name : Property; Item : Value);
      --  Append the declaration Name: Item.

      procedure Bad_Value;
      --  Drop the declaration, because its value isn't in the subset.

      procedure Border (First_Side, Last_Side : Positive);
      --  A border shorthand: width, style and colour, in any order, for
      --  the sides First_Side .. Last_Side, from 1, the top, to 4, the
      --  left.

      procedure Four_Sides (Sides : Side_Properties);
      --  One to four values, for the top, right, bottom and left.

      ---------
      -- Add --
      ---------

      procedure Add (Name : Property; Item : Value) is
      begin
         Into.Append (Declaration'(Name => Name, Item => Item,
                                   Line => Line));
      end Add;

      ---------------
      -- Bad_Value --
      ---------------

      procedure Bad_Value is
      begin
         Rose.UI.Add (Warnings, Source, Line,
                      Name & ": " & Raw & " isn't a value that Rose.UI "
                      & "reads");
      end Bad_Value;

      ------------
      -- Border --
      ------------

      procedure Border (First_Side, Last_Side : Positive) is
         Width       : Value := (Length_Value, Medium_Border);
         Style       : Value := (Keyword_Value, None);
         Shade       : Value := (Keyword_Value, Currentcolor);
         Have_Width  : Boolean := False;
         Have_Style  : Boolean := False;
         Have_Shade  : Boolean := False;
         Found       : Boolean;
         Item        : Value;
      begin
         if Count not in 1 .. 3 then
            Bad_Value;
            return;
         end if;

         for Part of Parts loop
            Parse_Single (Border_Top_Width, Part, Found, Item);
            if Found and then not Have_Width then
               Width := Item;
               Have_Width := True;
            else
               Parse_Single (Border_Top_Style, Part, Found, Item);
               if Found and then not Have_Style then
                  Style := Item;
                  Have_Style := True;
               else
                  Parse_Single (Border_Top_Color, Part, Found, Item);
                  if Found and then not Have_Shade then
                     Shade := Item;
                     Have_Shade := True;
                  else
                     Bad_Value;
                     return;
                  end if;
               end if;
            end if;
         end loop;

         for Side in First_Side .. Last_Side loop
            Add (Border_Widths (Side), Width);
            Add (Border_Styles (Side), Style);
            Add (Border_Colours (Side), Shade);
         end loop;
      end Border;

      ----------------
      -- Four_Sides --
      ----------------

      procedure Four_Sides (Sides : Side_Properties) is
         Items : array (1 .. 4) of Value;
         Found : Boolean;
      begin
         if Count not in 1 .. 4 then
            Bad_Value;
            return;
         end if;

         for Index in 1 .. Count loop
            Parse_Single (Sides (1), Parts (Index), Found, Items (Index));
            if not Found then
               Bad_Value;
               return;
            end if;
         end loop;

         if Count < 2 then
            Items (2) := Items (1);
         end if;
         if Count < 3 then
            Items (3) := Items (1);
         end if;
         if Count < 4 then
            Items (4) := Items (2);
         end if;

         for Index in Sides'Range loop
            Add (Sides (Index), Items (Index));
         end loop;
      end Four_Sides;

   begin
      if Name = "" then
         Rose.UI.Add (Warnings, Source, Line,
                      "a declaration has no property");
         return;
      elsif Raw = "" then
         Rose.UI.Add (Warnings, Source, Line, Name & " has no value");
         return;
      elsif Ada.Strings.Fixed.Index (Raw, "!") > 0 then
         Rose.UI.Add (Warnings, Source, Line,
                      Name & ": !important isn't in the subset, so the "
                      & "declaration is dropped");
         return;
      elsif Name'Length > 2
        and then Name (Name'First .. Name'First + 1) = "--"
      then
         Rose.UI.Add (Warnings, Source, Line,
                      Name & ": custom properties aren't in the subset");
         return;
      end if;

      if Name = "margin" then
         Four_Sides (Margins);
      elsif Name = "padding" then
         Four_Sides (Paddings);
      elsif Name = "border-width" then
         Four_Sides (Border_Widths);
      elsif Name = "border-style" then
         Four_Sides (Border_Styles);
      elsif Name = "border-color" then
         Four_Sides (Border_Colours);
      elsif Name = "border" then
         Border (1, 4);
      elsif Name = "border-top" then
         Border (1, 1);
      elsif Name = "border-right" then
         Border (2, 2);
      elsif Name = "border-bottom" then
         Border (3, 3);
      elsif Name = "border-left" then
         Border (4, 4);

      elsif Name = "gap" then
         declare
            Row, Column : Value;
            Found       : Boolean;
         begin
            if Count not in 1 .. 2 then
               Bad_Value;
               return;
            end if;

            Parse_Single (Row_Gap, Parts (1), Found, Row);
            if not Found then
               Bad_Value;
               return;
            end if;

            if Count = 2 then
               Parse_Single (Column_Gap, Parts (2), Found, Column);
               if not Found then
                  Bad_Value;
                  return;
               end if;
            else
               Column := Row;
            end if;

            Add (Row_Gap, Row);
            Add (Column_Gap, Column);
         end;

      else
         declare
            Longhand : Property := Property'First;
            Known    : Boolean := False;
            Found    : Boolean;
            Item     : Value;
         begin
            for P in Property loop
               if Property_Name (P) = Name
                 and then P not in Row_Gap | Column_Gap
               then
                  Longhand := P;
                  Known := True;
                  exit;
               end if;
            end loop;

            if not Known then
               Rose.UI.Add (Warnings, Source, Line,
                            Name & " isn't a property that Rose.UI reads");
               return;
            end if;

            if Count = 1 then
               Parse_Single (Longhand, Raw, Found, Item);
            else
               Found := False;
            end if;

            if Found then
               Add (Longhand, Item);
            elsif Longhand = Font_Family then
               Rose.UI.Add (Warnings, Source, Line,
                            "font-family: only monospace, until there "
                            & "are more fonts");
            elsif Longhand = Font_Size then
               Rose.UI.Add (Warnings, Source, Line,
                            "font-size: only 16px, until there are more "
                            & "fonts");
            else
               Bad_Value;
            end if;
         end;
      end if;
   end Parse_Declaration;

   ------------------------
   -- Parse_Declarations --
   ------------------------

   function Parse_Declarations
     (Text     : String;
      Source   : String;
      Line     : Positive;
      Warnings : in out Warning_List)
      return Rose.UI.Css.Declaration_List
   is
      Clean  : constant String :=
        Strip_Comments (Text, Source, Line, Warnings);
      Result : Declaration_List;
   begin
      if Clean'Length > 0 then
         Parse_Block (Clean, Clean'First, Clean'Last, Line, Source,
                      Warnings, Result);
      end if;
      return Result;
   end Parse_Declarations;

   --------------------
   -- Parse_Selector --
   --------------------

   procedure Parse_Selector
     (Text    : String;
      Result  : out Selector;
      Problem : out Unbounded_String)
   is
      Item     : constant String := Trim (Text);
      Index    : Positive := Item'First;
      Relation : Combinator := Descendant;

      function Read_Ident return String;
      --  A name, from Index, which is empty if there is none.

      ----------------
      -- Read_Ident --
      ----------------

      function Read_Ident return String is
         First : constant Positive := Index;
      begin
         if Index > Item'Last or else Item (Index) in '0' .. '9'
           or else (Item (Index) = '-' and then Index < Item'Last
                    and then Item (Index + 1) in '0' .. '9')
         then
            return "";
         end if;

         while Index <= Item'Last and then Is_Ident_Character (Item (Index))
         loop
            Index := Index + 1;
         end loop;
         return Item (First .. Index - 1);
      end Read_Ident;

   begin
      Result.Clear;
      Problem := Null_Unbounded_String;

      if Item = "" then
         Problem := To_Unbounded_String ("a selector is empty");
         return;
      end if;

      loop
         declare
            Part  : Compound_Selector;
            Empty : Boolean := True;
         begin
            Part.Relation := Relation;

            if Item (Index) = '*' then
               Index := Index + 1;
               Empty := False;
            elsif Item (Index) in 'a' .. 'z' | 'A' .. 'Z' then
               declare
                  Name  : constant String := Lower (Read_Ident);
                  Found : Boolean;
                  Kind  : Rose.UI.Documents.Element_Kind;
               begin
                  Rose.UI.Documents.Find_Element (Name, Found, Kind);
                  if not Found then
                     Problem := To_Unbounded_String
                       ("<" & Name & "> isn't an element that a page can "
                        & "have");
                     return;
                  end if;
                  Part.Any_Element := False;
                  Part.Element := Kind;
                  Empty := False;
               end;
            end if;

            while Index <= Item'Last loop
               case Item (Index) is
                  when '#' =>
                     Index := Index + 1;
                     declare
                        Name : constant String := Read_Ident;
                     begin
                        if Name = "" then
                           Problem := To_Unbounded_String
                             ("# names no id");
                           return;
                        elsif Length (Part.Id) > 0 then
                           Problem := To_Unbounded_String
                             ("an element has one id");
                           return;
                        end if;
                        Part.Id := To_Unbounded_String (Name);
                     end;

                  when '.' =>
                     Index := Index + 1;
                     declare
                        Name : constant String := Read_Ident;
                     begin
                        if Name = "" then
                           Problem := To_Unbounded_String
                             (". names no class");
                           return;
                        end if;
                        Part.Classes.Append (Name);
                     end;

                  when ':' =>
                     Index := Index + 1;
                     if Index <= Item'Last and then Item (Index) = ':' then
                        Problem := To_Unbounded_String
                          ("pseudo-elements, such as ::before, aren't in "
                           & "the subset");
                        return;
                     end if;

                     declare
                        Name  : constant String := Lower (Read_Ident);
                        Found : Boolean := False;
                     begin
                        for State in Pseudo_Class loop
                           if Lower (Pseudo_Class'Image (State)) = Name
                           then
                              Part.Pseudo (State) := True;
                              Found := True;
                           end if;
                        end loop;

                        if not Found then
                           Problem := To_Unbounded_String
                             (":" & Name & " isn't a pseudo-class that "
                              & "Rose.UI reads");
                           return;
                        end if;
                     end;

                  when '[' =>
                     Problem := To_Unbounded_String
                       ("attribute selectors aren't in the subset");
                     return;

                  when others =>
                     exit;
               end case;
               Empty := False;
            end loop;

            if Empty then
               Problem := To_Unbounded_String
                 ("'" & Item (Index) & "' can't start a selector");
               return;
            end if;

            Result.Append (Part);
         end;

         exit when Index > Item'Last;

         declare
            Had_Space : constant Boolean := Is_Space (Item (Index));
         begin
            while Is_Space (Item (Index)) loop
               Index := Index + 1;
            end loop;

            case Item (Index) is
               when '>' =>
                  Index := Index + 1;
                  while Index <= Item'Last and then Is_Space (Item (Index))
                  loop
                     Index := Index + 1;
                  end loop;
                  if Index > Item'Last then
                     Problem := To_Unbounded_String ("> has nothing after "
                                                     & "it");
                     return;
                  end if;
                  Relation := Child;

               when '+' | '~' =>
                  Problem := To_Unbounded_String
                    ("the " & Item (Index) & " combinator isn't in the "
                     & "subset");
                  return;

               when others =>
                  if not Had_Space then
                     Problem := To_Unbounded_String
                       ("'" & Item (Index) & "' can't be in a selector");
                     return;
                  end if;
                  Relation := Descendant;
            end case;
         end;
      end loop;
   end Parse_Selector;

   ------------------
   -- Parse_Single --
   ------------------

   procedure Parse_Single
     (Name  : Property;
      Text  : String;
      Found : out Boolean;
      Item  : out Value)
   is
      Word_Found   : Boolean;
      Word         : Keyword;
      Number_Found : Boolean;
      Amount       : Hundredths;
      Unit         : Unit_Kind;

      procedure Try_Length (Allow_Percent, Allow_Negative : Boolean);
      --  A length, or 0; or a percentage if Allow_Percent; and less than
      --  0 only if Allow_Negative.

      procedure Try_Number;
      --  A number, 0 or more, with no unit.

      procedure Try_Words (Words : Keyword_Set);
      --  One of Words.

      ----------------
      -- Try_Length --
      ----------------

      procedure Try_Length (Allow_Percent, Allow_Negative : Boolean) is
      begin
         if Found or else not Number_Found
           or else (Amount < 0 and then not Allow_Negative)
         then
            return;
         end if;

         if Unit = Pixels or else (Unit = No_Unit and then Amount = 0) then
            Item := (Length_Value, Amount);
            Found := True;
         elsif Unit = Percent and then Allow_Percent then
            Item := (Percentage_Value, Amount);
            Found := True;
         end if;
      end Try_Length;

      ----------------
      -- Try_Number --
      ----------------

      procedure Try_Number is
      begin
         if not Found and then Number_Found and then Unit = No_Unit
           and then Amount >= 0
         then
            Item := (Number_Value, Amount);
            Found := True;
         end if;
      end Try_Number;

      ---------------
      -- Try_Words --
      ---------------

      procedure Try_Words (Words : Keyword_Set) is
      begin
         if not Found and then Word_Found and then Words (Word) then
            Item := (Keyword_Value, Word);
            Found := True;
         end if;
      end Try_Words;

   begin
      Found := False;
      Item := (Keyword_Value, Auto);
      Find_Keyword (Text, Word_Found, Word);
      Number_Of (Text, Number_Found, Amount, Unit);

      case Name is
         when Width | Height | Min_Width | Min_Height | Flex_Basis =>
            Try_Length (Allow_Percent => True, Allow_Negative => False);
            Try_Words ((Auto => True, others => False));
         when Max_Width | Max_Height =>
            Try_Length (Allow_Percent => True, Allow_Negative => False);
            Try_Words ((None => True, others => False));
         when Margin_Top | Margin_Right | Margin_Bottom | Margin_Left =>
            Try_Length (Allow_Percent => True, Allow_Negative => True);
            Try_Words ((Auto => True, others => False));
         when Padding_Top | Padding_Right | Padding_Bottom | Padding_Left
            | Row_Gap | Column_Gap =>
            Try_Length (Allow_Percent => True, Allow_Negative => False);
         when Border_Top_Width | Border_Right_Width | Border_Bottom_Width
            | Border_Left_Width =>
            Try_Length (Allow_Percent => False, Allow_Negative => False);
         when Border_Top_Style | Border_Right_Style | Border_Bottom_Style
            | Border_Left_Style =>
            Try_Words ((Solid | None => True, others => False));
         when Border_Top_Color | Border_Right_Color | Border_Bottom_Color
            | Border_Left_Color | Color | Background_Color =>
            Colour_Of (Text, Found, Item);
         when Display =>
            Try_Words ((Block | Flex | None => True, others => False));
         when Flex_Direction =>
            Try_Words ((Row | Column => True, others => False));
         when Justify_Content =>
            Try_Words ((Flex_Start | Flex_End | Center | Space_Between
                       | Space_Around | Space_Evenly => True,
                        others => False));
         when Align_Items =>
            Try_Words ((Flex_Start | Flex_End | Center | Stretch => True,
                        others => False));
         when Align_Self =>
            Try_Words ((Auto | Flex_Start | Flex_End | Center | Stretch =>
                          True,
                        others => False));
         when Flex_Grow | Flex_Shrink =>
            Try_Number;
         when Overflow =>
            Try_Words ((Visible | Hidden | Auto => True, others => False));
         when Font_Family =>
            Try_Words ((Monospace => True, others => False));
         when Font_Size =>
            if Number_Found and then Unit = Pixels and then Amount = 1600
            then
               Item := (Length_Value, Amount);
               Found := True;
            end if;
         when Font_Weight =>
            Try_Words ((Normal | Bold => True, others => False));
         when Font_Style =>
            Try_Words ((Normal | Italic => True, others => False));
         when Text_Align =>
            Try_Words ((Left | Right | Center => True, others => False));
         when White_Space =>
            Try_Words ((Normal | Pre => True, others => False));
         when Cursor =>
            Try_Words ((Default | Rose.UI.Css.Text | Crosshair | Wait =>
                          True,
                        others => False));
         when Visibility =>
            Try_Words ((Visible | Hidden => True, others => False));
      end case;
   end Parse_Single;

   ----------------------
   -- Parse_Stylesheet --
   ----------------------

   function Parse_Stylesheet
     (Text       : String;
      Source     : String;
      Warnings   : in out Warning_List;
      First_Line : Positive := 1)
      return Rose.UI.Css.Stylesheet
   is
      Clean  : constant String :=
        Strip_Comments (Text, Source, First_Line, Warnings);
      Result : Stylesheet;
      Pos    : Positive := Clean'First;
      Line   : Positive := First_Line;

      procedure Advance;
      --  Move past one character, counting the lines.

      procedure Skip_Block (Closed : out Boolean);
      --  Move past a block, from its "{" to its "}", or to the end, when
      --  it isn't Closed.

      procedure Warn (At_Line : Positive; Message : String);

      -------------
      -- Advance --
      -------------

      procedure Advance is
      begin
         if Clean (Pos) = ASCII.LF then
            Line := Line + 1;
         end if;
         Pos := Pos + 1;
      end Advance;

      ----------------
      -- Skip_Block --
      ----------------

      procedure Skip_Block (Closed : out Boolean) is
         Depth : Natural := 0;
         Quote : Character := ASCII.NUL;
      begin
         Closed := False;
         while Pos <= Clean'Last loop
            declare
               Item : constant Character := Clean (Pos);
            begin
               Advance;
               if Quote /= ASCII.NUL then
                  if Item = Quote then
                     Quote := ASCII.NUL;
                  end if;
               elsif Item in '"' | ''' then
                  Quote := Item;
               elsif Item = '{' then
                  Depth := Depth + 1;
               elsif Item = '}' then
                  Depth := Depth - 1;
                  if Depth = 0 then
                     Closed := True;
                     exit;
                  end if;
               end if;
            end;
         end loop;
      end Skip_Block;

      ----------
      -- Warn --
      ----------

      procedure Warn (At_Line : Positive; Message : String) is
      begin
         Add (Warnings, Source, At_Line, Message);
      end Warn;

   begin
      loop
         while Pos <= Clean'Last and then Is_Space (Clean (Pos)) loop
            Advance;
         end loop;

         exit when Pos > Clean'Last;

         if Clean (Pos) = '@' then
            declare
               Rule_Line : constant Positive := Line;
               First     : constant Positive := Pos;
            begin
               Advance;
               while Pos <= Clean'Last
                 and then Is_Ident_Character (Clean (Pos))
               loop
                  Advance;
               end loop;

               Warn (Rule_Line, Clean (First .. Pos - 1)
                     & " rules aren't in the subset");

               while Pos <= Clean'Last
                 and then Clean (Pos) not in ';' | '{'
               loop
                  Advance;
               end loop;

               if Pos <= Clean'Last then
                  if Clean (Pos) = ';' then
                     Advance;
                  else
                     declare
                        Closed : Boolean;
                     begin
                        Skip_Block (Closed);
                     end;
                  end if;
               end if;
            end;

         elsif Clean (Pos) = '}' then
            Warn (Line, "a } closes nothing");
            Advance;

         else
            declare
               Rule_Line   : constant Positive := Line;
               First       : constant Positive := Pos;
               Quote       : Character := ASCII.NUL;
            begin
               while Pos <= Clean'Last
                 and then (Quote /= ASCII.NUL or else Clean (Pos) /= '{')
               loop
                  if Quote /= ASCII.NUL then
                     if Clean (Pos) = Quote then
                        Quote := ASCII.NUL;
                     end if;
                  elsif Clean (Pos) in '"' | ''' then
                     Quote := Clean (Pos);
                  end if;
                  Advance;
               end loop;

               if Pos > Clean'Last then
                  Warn (Rule_Line, """" & Trim (Clean (First .. Clean'Last))
                        & """ has no { ... }");
                  exit;
               end if;

               declare
                  Prelude     : constant String := Clean (First .. Pos - 1);
                  Block_First : constant Positive := Pos + 1;
                  Block_Line  : constant Positive := Line;
                  Block_Last  : Natural;
                  Rules       : Stylesheet;
                  Declarations : Declaration_List;
                  Problem     : Unbounded_String;
                  Start       : Positive := Prelude'First;
                  Closed      : Boolean;
               begin
                  Skip_Block (Closed);
                  if not Closed then
                     Warn (Rule_Line, "the rule is never closed with }");
                     Block_Last := Clean'Last;
                  else
                     Block_Last := Pos - 2;
                  end if;

                  if Block_Last >= Block_First then
                     Parse_Block (Clean, Block_First, Block_Last,
                                  Block_Line, Source, Warnings,
                                  Declarations);
                  end if;

                  for Index in Prelude'First .. Prelude'Last + 1 loop
                     if Index > Prelude'Last or else Prelude (Index) = ','
                     then
                        declare
                           Match : Selector;
                        begin
                           Parse_Selector (Prelude (Start .. Index - 1),
                                           Match, Problem);
                           exit when Length (Problem) > 0;
                           Rules.Append
                             (Rule'(Match        => Match,
                                    Weight       => Specificity_Of (Match),
                                    Declarations => Declarations,
                                    Line         => Rule_Line));
                        end;
                        Start := Index + 1;
                     end if;
                  end loop;

                  if Length (Problem) > 0 then
                     Warn (Rule_Line, Trim (Prelude) & ": "
                           & To_String (Problem)
                           & ", so the rule is dropped");
                  else
                     Result.Append (Rules);
                  end if;
               end;
            end;
         end if;
      end loop;

      return Result;
   end Parse_Stylesheet;

   -----------
   -- Split --
   -----------

   function Split (Text : String) return String_Vectors.Vector is
      Result : String_Vectors.Vector;
      Index  : Positive := Text'First;
   begin
      while Index <= Text'Last loop
         if Is_Space (Text (Index)) then
            Index := Index + 1;
         else
            declare
               First : constant Positive := Index;
               Depth : Natural := 0;
            begin
               while Index <= Text'Last
                 and then (Depth > 0 or else not Is_Space (Text (Index)))
               loop
                  if Text (Index) = '(' then
                     Depth := Depth + 1;
                  elsif Text (Index) = ')' and then Depth > 0 then
                     Depth := Depth - 1;
                  end if;
                  Index := Index + 1;
               end loop;
               Result.Append (Text (First .. Index - 1));
            end;
         end if;
      end loop;
      return Result;
   end Split;

   --------------------
   -- Strip_Comments --
   --------------------

   function Strip_Comments
     (Text       : String;
      Source     : String;
      First_Line : Positive;
      Warnings   : in out Warning_List)
      return String
   is
      Result : String := Text;
      Index  : Positive := Result'First;
      Quote  : Character := ASCII.NUL;
   begin
      while Index <= Result'Last loop
         if Quote /= ASCII.NUL then
            if Result (Index) = Quote then
               Quote := ASCII.NUL;
            end if;
            Index := Index + 1;
         elsif Result (Index) in '"' | ''' then
            Quote := Result (Index);
            Index := Index + 1;
         elsif Result (Index) = '/' and then Index < Result'Last
           and then Result (Index + 1) = '*'
         then
            declare
               Start : constant Positive := Index;
               Ended : Boolean := False;
            begin
               Index := Index + 2;
               while Index <= Result'Last loop
                  if Result (Index) = '*' and then Index < Result'Last
                    and then Result (Index + 1) = '/'
                  then
                     Index := Index + 2;
                     Ended := True;
                     exit;
                  end if;
                  Index := Index + 1;
               end loop;

               if not Ended then
                  Add (Warnings, Source,
                       First_Line + Lines_In (Result, Result'First,
                                              Start - 1),
                       "a comment never ends: end it with */");
               end if;

               for I in Start .. Index - 1 loop
                  if Result (I) /= ASCII.LF then
                     Result (I) := ' ';
                  end if;
               end loop;
            end;
         else
            Index := Index + 1;
         end if;
      end loop;
      return Result;
   end Strip_Comments;

   ----------
   -- Trim --
   ----------

   function Trim (Text : String) return String is
      First : Positive := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then Is_Space (Text (First)) loop
         First := First + 1;
      end loop;
      while Last >= First and then Is_Space (Text (Last)) loop
         Last := Last - 1;
      end loop;
      return Text (First .. Last);
   end Trim;

end Rose.UI.Css_Parser;
