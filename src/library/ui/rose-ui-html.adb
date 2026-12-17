with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Rose.UI.Text;

package body Rose.UI.Html is

   use Rose.UI.Documents;

   function Allowed
     (Kind      : Element_Kind;
      Attribute : Attribute_Kind)
      return Boolean;
   --  True if a Kind element may have Attribute.

   function Image (Value : Natural) return String;
   --  Value in decimal, with no space.

   function Is_Blank (Text : String) return Boolean;
   --  True if Text is only white space.

   function Is_Flow (Kind : Element_Kind) return Boolean;
   --  An element that may be in <body>, <div> and the other containers.

   function Is_Interactive (Kind : Element_Kind) return Boolean
   is (Kind in Label_Element | Button_Element | Input_Element
         | Textarea_Element | Select_Element);
   --  An element that can't be inside a <button>.

   function Is_Labelable (Kind : Element_Kind) return Boolean
   is (Kind in Button_Element | Input_Element | Textarea_Element
         | Select_Element | Progress_Element);
   --  An element that a <label for> can name.

   function Is_Name_Character (Item : Character) return Boolean
   is (Item in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | ':'
         | '.');
   --  A character of an element's or attribute's name.

   function Is_Number
     (Text     : String;
      Integral : Boolean)
      return Boolean;
   --  True if Text is a non-negative decimal number, with no sign, and
   --  with no fraction if Integral. A whole number has at most 9 digits,
   --  so that it fits a Natural.

   function Is_Phrasing (Kind : Element_Kind) return Boolean
   is (Kind in Span_Element | B_Element | I_Element | Br_Element
         | Label_Element | Button_Element | Input_Element
         | Textarea_Element | Select_Element | Progress_Element
         | Img_Element | Canvas_Element);
   --  An element that may be inside a paragraph.

   function Is_Space (Item : Character) return Boolean
   is (Item in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF);

   function Holds_Phrasing (Kind : Element_Kind) return Boolean
   is (Kind in P_Element | H1_Element | H2_Element | H3_Element
         | Span_Element | B_Element | I_Element | Label_Element
         | Button_Element | Progress_Element | Canvas_Element);
   --  An element whose content is phrasing content only.

   function Holds_Flow (Kind : Element_Kind) return Boolean
   is (Kind in Body_Element | Div_Element | Section_Element
         | Header_Element | Footer_Element | Nav_Element | Main_Element);
   --  An element whose content is any flow content.

   function Tag (Kind : Element_Kind) return String
   is ("<" & Tag_Name (Kind) & ">");

   function Lower (Text : String) return String
     renames Ada.Characters.Handling.To_Lower;

   procedure Read
     (Doc    : in out Document;
      Into   : Node_Id;
      Text   : String;
      Source : String);
   --  Read Text into Doc: a whole page if Into is No_Node, otherwise a
   --  fragment, as more content of Into.

   -------------
   -- Allowed --
   -------------

   function Allowed
     (Kind      : Element_Kind;
      Attribute : Attribute_Kind)
      return Boolean
   is
   begin
      case Attribute is
         when Id_Attribute | Class_Attribute | Style_Attribute
            | Hidden_Attribute | Title_Attribute | Data_Action_Attribute =>
            return True;
         when Lang_Attribute =>
            return Kind = Html_Element;
         when Charset_Attribute =>
            return Kind = Meta_Element;
         when Rel_Attribute | Href_Attribute =>
            return Kind = Link_Element;
         when For_Attribute =>
            return Kind = Label_Element;
         when Disabled_Attribute =>
            return Kind in Button_Element | Input_Element | Textarea_Element
              | Select_Element | Option_Element;
         when Type_Attribute | Name_Attribute | Checked_Attribute =>
            return Kind = Input_Element;
         when Value_Attribute =>
            return Kind in Input_Element | Option_Element | Progress_Element;
         when Selected_Attribute =>
            return Kind = Option_Element;
         when Placeholder_Attribute | Maxlength_Attribute =>
            return Kind in Input_Element | Textarea_Element;
         when Size_Attribute =>
            return Kind = Select_Element;
         when Max_Attribute =>
            return Kind = Progress_Element;
         when Src_Attribute | Alt_Attribute =>
            return Kind = Img_Element;
         when Width_Attribute | Height_Attribute =>
            return Kind = Canvas_Element;
      end case;
   end Allowed;

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
   begin
      return Ada.Strings.Fixed.Trim (Natural'Image (Value),
                                     Ada.Strings.Left);
   end Image;

   --------------
   -- Is_Blank --
   --------------

   function Is_Blank (Text : String) return Boolean is
   begin
      return (for all Item of Text => Is_Space (Item));
   end Is_Blank;

   -------------
   -- Is_Flow --
   -------------

   function Is_Flow (Kind : Element_Kind) return Boolean is
   begin
      return Is_Phrasing (Kind)
        or else Kind in Div_Element | Section_Element | Header_Element
          | Footer_Element | Nav_Element | Main_Element | P_Element
          | H1_Element | H2_Element | H3_Element;
   end Is_Flow;

   ---------------
   -- Is_Number --
   ---------------

   function Is_Number
     (Text     : String;
      Integral : Boolean)
      return Boolean
   is
      Point  : Boolean := False;
      Digits_Before : Boolean := False;
      Digits_After  : Boolean := False;
   begin
      if Integral and then Text'Length > 9 then
         return False;
      end if;

      for Item of Text loop
         if Item in '0' .. '9' then
            if Point then
               Digits_After := True;
            else
               Digits_Before := True;
            end if;
         elsif Item = '.' and then not Point and then not Integral then
            Point := True;
         else
            return False;
         end if;
      end loop;
      return Digits_Before and then (Digits_After or else not Point);
   end Is_Number;

   -----------
   -- Parse --
   -----------

   function Parse
     (Text   : String;
      Source : String)
      return Rose.UI.Documents.Document
   is
      Doc : Document;
   begin
      Read (Doc, No_Node, Text, Source);
      return Doc;
   end Parse;

   --------------------
   -- Parse_Fragment --
   --------------------

   procedure Parse_Fragment
     (Doc    : in out Rose.UI.Documents.Document;
      Parent : Rose.UI.Documents.Node_Id;
      Text   : String;
      Source : String)
   is
      Copy : Document := Doc;
   begin
      Read (Copy, Parent, Text, Source);
      Doc := Copy;
   end Parse_Fragment;

   ----------
   -- Read --
   ----------

   procedure Read
     (Doc    : in out Document;
      Into   : Node_Id;
      Text   : String;
      Source : String)
   is
      Pos     : Positive := Text'First;
      Line    : Positive := 1;
      Current : Node_Id := Into;
      --  The innermost element that is open: Into, or No_Node outside
      --  <html> for a whole page.

      procedure Advance (Count : Positive := 1);
      --  Move past Count characters, counting the lines.

      function At_End return Boolean is (Pos > Text'Last);

      procedure Check_Attributes (Node : Node_Id; Tag_Line : Positive);
      --  The checks that need all of an element's attributes: values,
      --  and the attributes that one depends on another.

      procedure Check_Labels;
      --  Every <label for> names a control on the page.

      procedure Check_Placement (Kind : Element_Kind);
      --  A Kind element may be the next child of Current.

      procedure Check_Text (Item : String; Text_Line : Positive);
      --  Item may be the next child of Current. Item isn't only white
      --  space.

      function Decode
        (First      : Positive;
         Last       : Natural;
         First_Line : Positive)
         return String;
      --  Text (First .. Last), which starts on First_Line, with its
      --  entities replaced.

      procedure Fail (Message : String)
        with No_Return;
      --  Refuse the page, at the current line.

      procedure Fail_At (At_Line : Positive; Message : String)
        with No_Return;
      --  Refuse the page, at At_Line.

      function Has_Ancestor (Kind : Element_Kind) return Boolean;
      --  True if Current, or an element that contains it, is a Kind
      --  element.

      function Looking_At (Item : String) return Boolean;
      --  True if the text at Pos is Item, in any case.

      function Peek (Offset : Natural := 0) return Character;
      --  The character Offset past Pos, or NUL past the end.

      procedure Read_Attributes
        (Node        : Node_Id;
         Self_Closed : out Boolean);
      --  The attributes of Node's start tag, and its end: ">", or "/>"
      --  when Self_Closed.

      procedure Read_Comment;
      --  A comment, from its "<!--".

      procedure Read_End_Tag;
      --  An end tag, from its "</".

      function Read_Name return String;
      --  A name, in lower case. Pos is at its first character, which is a
      --  letter.

      procedure Read_Raw_Text (Node : Node_Id);
      --  The content and end tag of a raw text element.

      procedure Read_Start_Tag;
      --  A start tag, from its "<", and the content of a raw text element.

      procedure Read_Text;
      --  Text, up to the next "<" or the end.

      procedure Skip_Space;
      --  Move past white space.

      -------------
      -- Advance --
      -------------

      procedure Advance (Count : Positive := 1) is
      begin
         for I in 1 .. Count loop
            exit when At_End;
            if Text (Pos) = ASCII.LF then
               Line := Line + 1;
            end if;
            Pos := Pos + 1;
         end loop;
      end Advance;

      ----------------------
      -- Check_Attributes --
      ----------------------

      procedure Check_Attributes (Node : Node_Id; Tag_Line : Positive) is
         Kind : constant Element_Kind := Doc.Kind (Node);

         function Has (Attribute : Attribute_Kind) return Boolean
         is (Doc.Has_Attribute (Node, Attribute));

         function Value (Attribute : Attribute_Kind) return String
         is (Doc.Attribute (Node, Attribute));

         procedure Need (Attribute : Attribute_Kind);
         --  Node must have Attribute.

         procedure Number
           (Attribute : Attribute_Kind;
            Integral  : Boolean);
         --  If Node has Attribute, its value is a number.

         procedure Not_Empty (Attribute : Attribute_Kind);
         --  If Node has Attribute, its value isn't empty.

         ----------
         -- Need --
         ----------

         procedure Need (Attribute : Attribute_Kind) is
         begin
            if not Has (Attribute) then
               Fail_At (Tag_Line, Tag (Kind) & " needs "
                        & Attribute_Name (Attribute) & "=""...""");
            end if;
         end Need;

         ---------------
         -- Not_Empty --
         ---------------

         procedure Not_Empty (Attribute : Attribute_Kind) is
         begin
            if Has (Attribute) and then Value (Attribute) = "" then
               Fail_At (Tag_Line, Attribute_Name (Attribute)
                        & " is empty, in " & Tag (Kind));
            end if;
         end Not_Empty;

         ------------
         -- Number --
         ------------

         procedure Number
           (Attribute : Attribute_Kind;
            Integral  : Boolean)
         is
         begin
            if Has (Attribute)
              and then not Is_Number (Value (Attribute), Integral)
            then
               Fail_At (Tag_Line, Attribute_Name (Attribute) & "="""
                        & Value (Attribute) & """ isn't "
                        & (if Integral then "a whole number"
                           else "a number")
                        & ", in " & Tag (Kind));
            end if;
         end Number;

      begin
         Not_Empty (Id_Attribute);
         if Has (Id_Attribute) then
            for Item of Value (Id_Attribute) loop
               if Is_Space (Item) then
                  Fail_At (Tag_Line, "id=""" & Value (Id_Attribute)
                           & """ has a space in it");
               end if;
            end loop;
         end if;

         Not_Empty (Data_Action_Attribute);
         Not_Empty (Lang_Attribute);
         Not_Empty (For_Attribute);
         Number (Maxlength_Attribute, Integral => True);
         Number (Size_Attribute, Integral => True);
         Number (Width_Attribute, Integral => True);
         Number (Height_Attribute, Integral => True);

         case Kind is
            when Meta_Element =>
               Need (Charset_Attribute);
               if Lower (Value (Charset_Attribute)) /= "utf-8" then
                  Fail_At (Tag_Line, "a page is UTF-8: write "
                           & "<meta charset=""utf-8"">");
               end if;

            when Link_Element =>
               Need (Rel_Attribute);
               Need (Href_Attribute);
               Not_Empty (Href_Attribute);
               if Lower (Value (Rel_Attribute)) /= "stylesheet" then
                  Fail_At (Tag_Line, "rel=""" & Value (Rel_Attribute)
                           & """: a <link> names a stylesheet, with "
                           & "rel=""stylesheet""");
               end if;

            when Input_Element =>
               declare
                  Input_Type : constant String :=
                    (if Has (Type_Attribute)
                     then Lower (Value (Type_Attribute))
                     else "text");
               begin
                  if Input_Type /= "text" and then Input_Type /= "password"
                    and then Input_Type /= "checkbox"
                    and then Input_Type /= "radio"
                  then
                     Fail_At (Tag_Line, "type=""" & Value (Type_Attribute)
                              & """: an <input> is text, password, "
                              & "checkbox or radio");
                  end if;

                  if Has (Type_Attribute) then
                     Doc.Set_Attribute (Node, Type_Attribute, Input_Type);
                  end if;

                  if Input_Type in "checkbox" | "radio" then
                     if Has (Placeholder_Attribute)
                       or else Has (Maxlength_Attribute)
                     then
                        Fail_At (Tag_Line, "a " & Input_Type
                                 & " has no placeholder or maxlength");
                     end if;
                  elsif Has (Checked_Attribute) then
                     Fail_At (Tag_Line, "only a checkbox or a radio "
                              & "button can be checked");
                  end if;

                  if Input_Type = "radio" then
                     Need (Name_Attribute);
                     Not_Empty (Name_Attribute);
                  end if;
               end;

            when Select_Element =>
               if Has (Size_Attribute)
                 and then Natural'Value (Value (Size_Attribute)) = 0
               then
                  Fail_At (Tag_Line, "size=""0"": a <select> shows at "
                           & "least one row");
               end if;

            when Progress_Element =>
               Number (Value_Attribute, Integral => False);
               Number (Max_Attribute, Integral => False);
               if Has (Max_Attribute)
                 and then (for all Item of Value (Max_Attribute) =>
                             Item in '0' | '.')
               then
                  Fail_At (Tag_Line, "max=""" & Value (Max_Attribute)
                           & """: a <progress>'s max is more than 0");
               end if;

            when Img_Element =>
               Need (Src_Attribute);
               Not_Empty (Src_Attribute);

            when others =>
               null;
         end case;
      end Check_Attributes;

      ------------------
      -- Check_Labels --
      ------------------

      procedure Check_Labels is
      begin
         for Node in 1 .. Doc.Last_Node loop
            if Doc.Is_Element (Node)
              and then Doc.Kind (Node) = Label_Element
              and then Doc.Has_Attribute (Node, For_Attribute)
            then
               declare
                  Name   : constant String :=
                    Doc.Attribute (Node, For_Attribute);
                  Target : constant Node_Id := Doc.Element_By_Id (Name);
               begin
                  if Target = No_Node then
                     Fail_At (Doc.Line (Node), "<label for=""" & Name
                              & """> names no element");
                  elsif not Is_Labelable (Doc.Kind (Target)) then
                     Fail_At (Doc.Line (Node), "<label for=""" & Name
                              & """> names a "
                              & Tag (Doc.Kind (Target))
                              & ", which isn't a control");
                  end if;
               end;
            end if;
         end loop;
      end Check_Labels;

      ---------------------
      -- Check_Placement --
      ---------------------

      procedure Check_Placement (Kind : Element_Kind) is
      begin
         if Current = No_Node then
            if Kind /= Html_Element then
               Fail (Tag (Kind) & " is outside <html>");
            elsif Doc.Root /= No_Node then
               Fail ("a page has one <html>");
            end if;
            return;
         end if;

         declare
            Parent_Kind : constant Element_Kind := Doc.Kind (Current);
            Context     : constant String :=
              Tag (Kind) & " can't be inside " & Tag (Parent_Kind);
         begin
            case Kind is
               when Html_Element =>
                  Fail ("a page has one <html>");
               when Head_Element =>
                  if Parent_Kind /= Html_Element then
                     Fail ("<head> belongs in <html>");
                  elsif Doc.First_Child (Current) /= No_Node then
                     Fail ("<head> comes first in <html>");
                  end if;
                  return;
               when Body_Element =>
                  if Parent_Kind /= Html_Element then
                     Fail ("<body> belongs in <html>");
                  elsif Doc.Child_Element (Current, Body_Element)
                    /= No_Node
                  then
                     Fail ("a page has one <body>");
                  end if;
                  return;
               when Title_Element | Meta_Element | Link_Element
                  | Style_Element =>
                  if Parent_Kind /= Head_Element then
                     Fail (Tag (Kind) & " belongs in <head>");
                  elsif Kind = Title_Element
                    and then Doc.Child_Element (Current, Title_Element)
                      /= No_Node
                  then
                     Fail ("a page has one <title>");
                  end if;
                  return;
               when Option_Element =>
                  if Parent_Kind /= Select_Element then
                     Fail ("<option> belongs in a <select>");
                  end if;
                  return;
               when others =>
                  null;
            end case;

            case Parent_Kind is
               when Html_Element =>
                  Fail (Tag (Kind) & " belongs in <body>");
               when Head_Element =>
                  Fail (Tag (Kind) & " belongs in <body>, not <head>");
               when Select_Element =>
                  Fail ("a <select> holds only <option>s");
               when Option_Element =>
                  Fail ("an <option> holds only text");
               when others =>
                  if Holds_Flow (Parent_Kind) then
                     if not Is_Flow (Kind) then
                        Fail (Context);
                     end if;
                  elsif Holds_Phrasing (Parent_Kind) then
                     if not Is_Phrasing (Kind) then
                        Fail (Context);
                     end if;
                  else
                     Fail (Context);
                  end if;
            end case;

            if Is_Interactive (Kind) and then Has_Ancestor (Button_Element)
            then
               Fail (Tag (Kind) & " can't be inside a <button>");
            end if;

            if Kind = Label_Element and then Has_Ancestor (Label_Element)
            then
               Fail ("<label> can't be inside a <label>");
            end if;

            if Kind = Progress_Element
              and then Has_Ancestor (Progress_Element)
            then
               Fail ("<progress> can't be inside a <progress>");
            end if;
         end;
      end Check_Placement;

      ----------------
      -- Check_Text --
      ----------------

      procedure Check_Text (Item : String; Text_Line : Positive) is
         pragma Unreferenced (Item);
      begin
         if Current = No_Node then
            Fail_At (Text_Line, "text outside <html>");
         end if;

         case Doc.Kind (Current) is
            when Html_Element | Head_Element =>
               Fail_At (Text_Line, "text in " & Tag (Doc.Kind (Current))
                        & ": it belongs in <body>");
            when Select_Element =>
               Fail_At (Text_Line, "text in a <select>: it belongs in "
                        & "an <option>");
            when others =>
               null;
         end case;
      end Check_Text;

      ------------
      -- Decode --
      ------------

      function Decode
        (First      : Positive;
         Last       : Natural;
         First_Line : Positive)
         return String
      is
         use Ada.Strings.Unbounded;
         Result    : Unbounded_String;
         Index     : Positive := First;
         Text_Line : Positive := First_Line;
      begin
         while Index <= Last loop
            if Text (Index) = '&'
              and then Index < Last
              and then Text (Index + 1) in
                'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '#'
            then
               declare
                  Stop : Positive := Index + 1;
               begin
                  while Stop < Last
                    and then Text (Stop + 1) in
                      'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '#'
                  loop
                     Stop := Stop + 1;
                  end loop;

                  declare
                     Name : constant String := Text (Index + 1 .. Stop);
                     Ends : constant Boolean :=
                       Stop < Last and then Text (Stop + 1) = ';';
                  begin
                     if Name = "amp" or else Name = "lt"
                       or else Name = "gt" or else Name = "quot"
                       or else Name = "nbsp"
                     then
                        if not Ends then
                           Fail_At (Text_Line, "&" & Name
                                    & " needs its ;");
                        end if;
                        Append
                          (Result,
                           (if Name = "amp" then "&"
                            elsif Name = "lt" then "<"
                            elsif Name = "gt" then ">"
                            elsif Name = "quot" then """"
                            else Rose.UI.Text.Encode (16#A0#)));
                        Index := Stop + 2;

                     elsif Name (Name'First) = '#' then
                        declare
                           Hex    : constant Boolean :=
                             Name'Length > 1
                             and then Name (Name'First + 1) in 'x' | 'X';
                           Digits_First : constant Positive :=
                             Name'First + (if Hex then 2 else 1);
                           Code   : Natural := 0;
                        begin
                           if not Ends
                             or else Digits_First > Name'Last
                             or else Name'Last - Digits_First > 6
                           then
                              Fail_At (Text_Line, "&" & Name
                                       & " is no character: write "
                                       & "&#NNN; or &#xHHH;");
                           end if;

                           for Item of Name (Digits_First .. Name'Last) loop
                              if Item in '0' .. '9' then
                                 Code := Code * (if Hex then 16 else 10)
                                   + Character'Pos (Item)
                                   - Character'Pos ('0');
                              elsif Hex and then Item in 'a' .. 'f' then
                                 Code := Code * 16 + Character'Pos (Item)
                                   - Character'Pos ('a') + 10;
                              elsif Hex and then Item in 'A' .. 'F' then
                                 Code := Code * 16 + Character'Pos (Item)
                                   - Character'Pos ('A') + 10;
                              else
                                 Fail_At (Text_Line, "&" & Name
                                          & "; is no character");
                              end if;
                           end loop;

                           if not Rose.UI.Text.Is_Valid_Code_Point (Code)
                           then
                              Fail_At (Text_Line, "&" & Name
                                       & "; is no character");
                           end if;

                           Append (Result,
                                   Rose.UI.Text.Encode
                                     (Rose.UI.Text.Code_Point (Code)));
                           Index := Stop + 2;
                        end;

                     elsif Ends then
                        Fail_At (Text_Line, "&" & Name
                                 & "; isn't an entity that a page may "
                                 & "use: write &amp;" & Name & ";");

                     else
                        --  An ampersand that starts no entity is itself,
                        --  as in HTML: "AT&T".

                        Append (Result, '&');
                        Index := Index + 1;
                     end if;
                  end;
               end;
            else
               if Text (Index) = ASCII.LF then
                  Text_Line := Text_Line + 1;
               end if;
               if Text (Index) /= ASCII.CR then
                  Append (Result, Text (Index));
               end if;
               Index := Index + 1;
            end if;
         end loop;
         return To_String (Result);
      end Decode;

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         Fail_At (Line, Message);
      end Fail;

      -------------
      -- Fail_At --
      -------------

      procedure Fail_At (At_Line : Positive; Message : String) is
      begin
         raise Load_Error with Source & ":" & Image (At_Line) & ": "
           & Message;
      end Fail_At;

      ------------------
      -- Has_Ancestor --
      ------------------

      function Has_Ancestor (Kind : Element_Kind) return Boolean is
         Node : Node_Id := Current;
      begin
         while Node /= No_Node loop
            if Doc.Kind (Node) = Kind then
               return True;
            end if;
            Node := Doc.Parent (Node);
         end loop;
         return False;
      end Has_Ancestor;

      ----------------
      -- Looking_At --
      ----------------

      function Looking_At (Item : String) return Boolean is
      begin
         return Text'Last - Pos + 1 >= Item'Length
           and then Lower (Text (Pos .. Pos + Item'Length - 1))
             = Lower (Item);
      end Looking_At;

      ----------
      -- Peek --
      ----------

      function Peek (Offset : Natural := 0) return Character is
      begin
         if Text'Last - Pos < Offset then
            return ASCII.NUL;
         else
            return Text (Pos + Offset);
         end if;
      end Peek;

      ---------------------
      -- Read_Attributes --
      ---------------------

      procedure Read_Attributes
        (Node        : Node_Id;
         Self_Closed : out Boolean)
      is
         Kind     : constant Element_Kind := Doc.Kind (Node);
         Tag_Line : constant Positive := Line;
         Spaced   : Boolean := False;
         --  White space was skipped after a boolean attribute that has no
         --  value, while looking for its "=".
      begin
         loop
            declare
               Had_Space : constant Boolean := Spaced or else Is_Space (Peek);
            begin
               Spaced := False;
               Skip_Space;

               if At_End then
                  Fail_At (Tag_Line, Tag (Kind) & "'s tag never ends");
               elsif Peek = '>' then
                  Advance;
                  Self_Closed := False;
                  exit;
               elsif Peek = '/' and then Peek (1) = '>' then
                  Advance (2);
                  Self_Closed := True;
                  exit;
               elsif not Had_Space then
                  Fail ("attributes are separated by spaces, in "
                        & Tag (Kind));
               elsif not Is_Name_Character (Peek)
                 or else Peek not in 'a' .. 'z' | 'A' .. 'Z'
               then
                  Fail ("'" & Peek & "' starts no attribute, in "
                        & Tag (Kind));
               end if;
            end;

            declare
               Name      : constant String := Read_Name;
               Found     : Boolean;
               Attribute : Attribute_Kind;
            begin
               if Name'Length > 2
                 and then Name (Name'First .. Name'First + 1) = "on"
               then
                  Fail (Name & ": its value would be script, which "
                        & "Rose.UI never runs; name a handler with "
                        & "data-action");
               end if;

               Find_Attribute (Name, Found, Attribute);
               if not Found then
                  Fail ("unknown attribute " & Name & ", in " & Tag (Kind));
               elsif not Allowed (Kind, Attribute) then
                  Fail (Tag (Kind) & " has no " & Name & " attribute");
               elsif Doc.Has_Attribute (Node, Attribute) then
                  Fail (Tag (Kind) & " has " & Name & " twice");
               end if;

               declare
                  After_Name : constant Positive := Pos;
               begin
                  Skip_Space;
                  Spaced := Pos > After_Name;
               end;

               if Peek = '=' then
                  Advance;
                  Skip_Space;
                  if Peek not in '"' | ''' then
                     Fail ("the value of " & Name & " needs quotes, in "
                           & Tag (Kind));
                  end if;

                  declare
                     Quote      : constant Character := Peek;
                     Value_Line : constant Positive := Line;
                     First      : constant Positive := Pos + 1;
                  begin
                     Advance;
                     while not At_End and then Peek /= Quote loop
                        Advance;
                     end loop;

                     if At_End then
                        Fail_At (Value_Line, "the value of " & Name
                                 & " never ends");
                     end if;

                     declare
                        Value : constant String :=
                          Decode (First, Pos - 1, Value_Line);
                     begin
                        Advance;
                        if Is_Boolean (Attribute) then
                           if Value /= "" and then Lower (Value) /= Name
                           then
                              Fail_At (Value_Line,
                                       Name & " is there or not, and "
                                       & "has no value");
                           end if;
                           Doc.Set_Attribute (Node, Attribute, "");

                        elsif Attribute = Id_Attribute
                          and then Doc.Element_By_Id (Value) /= No_Node
                        then
                           Fail_At (Value_Line,
                                    "id=""" & Value & """ is already on "
                                    & "line "
                                    & Image (Doc.Line
                                      (Doc.Element_By_Id (Value))));
                        else
                           Doc.Set_Attribute (Node, Attribute, Value);
                        end if;
                     end;
                  end;

               elsif Is_Boolean (Attribute) then
                  Doc.Set_Attribute (Node, Attribute, "");
               else
                  Fail (Name & " needs a value, in quotes, in "
                        & Tag (Kind));
               end if;
            end;
         end loop;

         Check_Attributes (Node, Tag_Line);
      end Read_Attributes;

      ------------------
      -- Read_Comment --
      ------------------

      procedure Read_Comment is
         Comment_Line : constant Positive := Line;
      begin
         Advance (4);
         while not At_End and then not Looking_At ("-->") loop
            Advance;
         end loop;

         if At_End then
            Fail_At (Comment_Line, "a comment never ends: end it with -->");
         end if;
         Advance (3);
      end Read_Comment;

      ------------------
      -- Read_End_Tag --
      ------------------

      procedure Read_End_Tag is
      begin
         Advance (2);
         if Peek not in 'a' .. 'z' | 'A' .. 'Z' then
            Fail ("""</"" starts no end tag: write &lt;/");
         end if;

         declare
            Name  : constant String := Read_Name;
            Found : Boolean;
            Kind  : Element_Kind;
         begin
            Skip_Space;
            if Peek /= '>' then
               Fail ("</" & Name & " never ends: end it with >");
            end if;
            Advance;

            Find_Element (Name, Found, Kind);
            if not Found then
               Fail ("unknown element </" & Name & ">");
            elsif Is_Void (Kind) then
               Fail (Tag (Kind) & " has no end tag");
            elsif Current = Into then
               Fail ("</" & Name & "> closes nothing");
            elsif Doc.Kind (Current) /= Kind then
               if Has_Ancestor (Kind) then
                  Fail (Tag (Doc.Kind (Current)) & " on line "
                        & Image (Doc.Line (Current))
                        & " isn't closed before </" & Name & ">");
               else
                  Fail ("</" & Name & "> closes nothing");
               end if;
            end if;

            Current := Doc.Parent (Current);
         end;
      end Read_End_Tag;

      ---------------
      -- Read_Name --
      ---------------

      function Read_Name return String is
         First : constant Positive := Pos;
      begin
         while not At_End and then Is_Name_Character (Peek) loop
            Advance;
         end loop;
         return Lower (Text (First .. Pos - 1));
      end Read_Name;

      -------------------
      -- Read_Raw_Text --
      -------------------

      procedure Read_Raw_Text (Node : Node_Id) is
         Kind      : constant Element_Kind := Doc.Kind (Node);
         Close     : constant String := "</" & Tag_Name (Kind);
         Text_Line : Positive := Line;
         First     : Positive := Pos;
      begin
         --  As in HTML, a newline just after <textarea> isn't part of its
         --  text.

         if Kind = Textarea_Element then
            if Peek = ASCII.CR and then Peek (1) = ASCII.LF then
               Advance (2);
            elsif Peek = ASCII.LF then
               Advance;
            end if;
            First := Pos;
            Text_Line := Line;
         end if;

         while not At_End
           and then not (Looking_At (Close)
                         and then (Is_Space (Peek (Close'Length))
                                   or else Peek (Close'Length) = '>'))
         loop
            Advance;
         end loop;

         if At_End then
            Fail_At (Doc.Line (Node), Tag (Kind) & " is never closed");
         end if;

         if Pos > First then
            declare
               Content : constant String :=
                 (if Kind = Style_Element then Text (First .. Pos - 1)
                  else Decode (First, Pos - 1, Text_Line));
            begin
               if Content /= "" then
                  Doc.Append_Text (Node, Content, Text_Line);
               end if;
            end;
         end if;

         Advance (Close'Length);
         Skip_Space;
         if Peek /= '>' then
            Fail (Close & " never ends: end it with >");
         end if;
         Advance;
      end Read_Raw_Text;

      --------------------
      -- Read_Start_Tag --
      --------------------

      procedure Read_Start_Tag is
         Tag_Line : constant Positive := Line;
      begin
         Advance;
         declare
            Name        : constant String := Read_Name;
            Found       : Boolean;
            Kind        : Element_Kind;
            Node        : Node_Id;
            Self_Closed : Boolean;
         begin
            Find_Element (Name, Found, Kind);
            if not Found then
               Fail_At (Tag_Line, "unknown element <" & Name & ">");
            end if;

            Check_Placement (Kind);
            Doc.Append_Element (Current, Kind, Tag_Line, Node);
            Read_Attributes (Node, Self_Closed);

            if Self_Closed and then not Is_Void (Kind) then
               Fail_At (Tag_Line, "<" & Name & "/> isn't closed: only "
                        & "void elements, such as <br/>, end with />");
            end if;

            if Is_Raw_Text (Kind) then
               Read_Raw_Text (Node);
            elsif not Is_Void (Kind) then
               Current := Node;
            end if;
         end;
      end Read_Start_Tag;

      ---------------
      -- Read_Text --
      ---------------

      procedure Read_Text is
         First     : constant Positive := Pos;
         Text_Line : constant Positive := Line;
      begin
         while not At_End and then Peek /= '<' loop
            Advance;
         end loop;

         declare
            Raw : constant String := Text (First .. Pos - 1);
         begin
            if Is_Blank (Raw) then
               if Current /= No_Node
                 and then Doc.Kind (Current) not in
                   Html_Element | Head_Element | Select_Element
               then
                  Doc.Append_Text (Current, Decode (First, Pos - 1,
                                   Text_Line), Text_Line);
               end if;
            else
               Check_Text (Raw, Text_Line);
               Doc.Append_Text
                 (Current, Decode (First, Pos - 1, Text_Line), Text_Line);
            end if;
         end;
      end Read_Text;

      ----------------
      -- Skip_Space --
      ----------------

      procedure Skip_Space is
      begin
         while not At_End and then Is_Space (Peek) loop
            Advance;
         end loop;
      end Skip_Space;

   begin
      declare
         Bad : constant Natural := Rose.UI.Text.First_Invalid (Text);
      begin
         if Bad /= 0 then
            Fail_At (1 + Ada.Strings.Fixed.Count
                       (Text (Text'First .. Bad), (1 => ASCII.LF)),
                     "the page isn't UTF-8");
         end if;
      end;

      if Looking_At (Character'Val (16#EF#) & Character'Val (16#BB#)
                     & Character'Val (16#BF#))
      then
         Advance (3);
      end if;

      Skip_Space;
      while Looking_At ("<!--") loop
         Read_Comment;
         Skip_Space;
      end loop;

      if Into = No_Node and then Looking_At ("<!doctype") then
         Advance (9);
         Skip_Space;
         if not Looking_At ("html") then
            Fail ("a page is HTML: write <!DOCTYPE html>");
         end if;
         Advance (4);
         Skip_Space;
         if Peek /= '>' then
            Fail ("a page is HTML: write <!DOCTYPE html>");
         end if;
         Advance;
      end if;

      while not At_End loop
         if Looking_At ("<!--") then
            Read_Comment;
         elsif Looking_At ("<!") then
            Fail ("""<!"" starts no comment: write <!-- ... -->");
         elsif Peek = '<' and then Peek (1) = '/' then
            Read_End_Tag;
         elsif Peek = '<' then
            if Peek (1) not in 'a' .. 'z' | 'A' .. 'Z' then
               Fail ("""<"" starts no tag: write &lt;");
            end if;
            Read_Start_Tag;
         else
            Read_Text;
         end if;
      end loop;

      if Current /= Into then
         Fail_At (Doc.Line (Current), Tag (Doc.Kind (Current))
                  & " is never closed");
      elsif Into /= No_Node then
         null;
      elsif Doc.Root = No_Node then
         Fail ("a page has an <html> element");
      elsif Doc.Child_Element (Doc.Root, Body_Element) = No_Node then
         Fail_At (Doc.Line (Doc.Root), "<html> has no <body>");
      end if;

      Check_Labels;
   end Read;

end Rose.UI.Html;
