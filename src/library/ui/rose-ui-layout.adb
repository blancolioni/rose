with Ada.Strings.Unbounded;

with Rose.UI.Css;
with Rose.UI.Fonts;

package body Rose.UI.Layout is

   package Css renames Rose.UI.Css;

   use Ada.Strings.Unbounded;
   use Rose.UI.Boxes;
   use Rose.UI.Documents;
   use Rose.UI.Styles;
   use type Css.Keyword;
   use type Css.Hundredths;

   No_Size : constant Integer := -1;
   --  An indefinite size, such as a height that is auto.

   Unlimited : constant Integer := Integer'Last / 4;
   --  No limit: a max-width of none, and the width that text is measured
   --  in to find its widest.

   Everywhere : constant Rectangle := (-2 ** 24, -2 ** 24, 2 ** 25, 2 ** 25);
   --  A clip that cuts nothing.

   Arrow_Width    : constant := 16;
   Check_Size     : constant := 12;
   Progress_Width : constant := 160;
   Input_Columns  : constant := 20;
   Textarea_Rows  : constant := 2;
   Canvas_Width   : constant := 300;
   Canvas_Height  : constant := 150;

   type Context
     (Doc    : not null access constant Document;
      Styles : not null access constant Style_List;
      Images : not null access constant Image_Size_List)
   is limited record
      Boxes : Box_List;
   end record;
   --  A layout in progress: the page, its styles, and the boxes so far.

   type Token_Kind is (Word_Token, Space_Token, Newline_Token);

   type Side_Array is array (Positive range <>) of Side;

   type Line_Item is record
      Atom  : Boolean := False;
      Node  : Node_Id := No_Node;
      Index : Natural := 0;
   end record;
   --  Something on the line being laid out: a control, or the Index'th
   --  fragment of a text node.

   package Line_Vectors is new Ada.Containers.Vectors (Positive, Line_Item);

   type Flex_Item is record
      First, Last  : Node_Id := No_Node;
      Anonymous    : Boolean := False;
      Margin_Start : Integer := 0;
      Margin_End   : Integer := 0;
      Auto_Start   : Boolean := False;
      Auto_End     : Boolean := False;
      Extra_Start  : Integer := 0;
      Extra_End    : Integer := 0;
      Base         : Integer := 0;
      Size         : Integer := 0;
      Low          : Integer := 0;
      High         : Integer := Unlimited;
      Grow         : Css.Hundredths := 0;
      Shrink       : Css.Hundredths := 0;
      Align        : Align_Value := Css.Stretch;
      Cross_Width  : Integer := No_Size;
      Position     : Integer := 0;
   end record;
   --  An item of a flex container: an element (First = Last), or a run
   --  of text, First to Last, that is Anonymous. Sizes are of the border
   --  box on the main axis, and the margins are on it too, with the space
   --  that auto margins take as Extra. Cross_Width is the width a column's
   --  item is stretched to, and Position where its margin box starts on
   --  the main axis.

   package Item_Vectors is new Ada.Containers.Vectors (Positive, Flex_Item);

   function Style (C : Context; Node : Node_Id) return Computed_Style
   is (C.Styles.Element (Positive (Node)));

   function Clamp (Value, Low, High : Integer) return Integer
   is (Integer'Max (Low, Integer'Min (Value, High)));
   --  Value, no more than High and no less than Low: Low wins, as
   --  min-width wins over max-width in CSS.

   function Is_Space (Ch : Character) return Boolean
   is (Ch in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF);

   function Is_Control (Kind : Element_Kind) return Boolean
   is (Kind in Button_Element | Input_Element | Textarea_Element
         | Select_Element | Progress_Element | Img_Element
         | Canvas_Element);

   function Outer_Width (C : Context; Node : Node_Id) return Integer
   is (C.Boxes (Positive (Node)).Border_Box.Width
       + C.Boxes (Positive (Node)).Margin (Left)
       + C.Boxes (Positive (Node)).Margin (Right));
   --  The width of an element's margin box, once it is laid out.

   function Outer_Height (C : Context; Node : Node_Id) return Integer
   is (C.Boxes (Positive (Node)).Border_Box.Height
       + C.Boxes (Positive (Node)).Margin (Top)
       + C.Boxes (Positive (Node)).Margin (Bottom));

   procedure Atom_Size
     (C      : Context;
      Node   : Node_Id;
      Width  : out Natural;
      Height : out Natural);
   --  The size of the content box of a control other than a button, from
   --  its attributes and options.

   function Attribute_Number
     (C         : Context;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Default   : Natural)
      return Natural;
   --  Node's attribute as a whole number, or Default if it hasn't it, or
   --  it isn't one.

   function Collapse (Text : String) return String;
   --  Text's words, with one space between each, as an option shows it.

   function Content_Max_Width
     (C    : in out Context;
      Node : Node_Id)
      return Natural;
   --  The widest that Node's content box would be if its text were never
   --  wrapped: max-content in CSS.

   function Element_Text (C : Context; Node : Node_Id) return String;
   --  The text in Node and its descendants, one after another.

   procedure Extent
     (C      : Context;
      Node   : Node_Id;
      Right  : in out Integer;
      Bottom : in out Integer);
   --  Extend Right and Bottom to the right and bottom of each of Node's
   --  descendants that are shown, and their margins. A descendant that
   --  clips counts only with its own box.

   procedure Flow_Text
     (C       : in out Context;
      First   : Node_Id;
      Last    : Node_Id;
      X, Y    : Integer;
      Width   : Natural;
      Align   : Text_Align_Value;
      Measure : Boolean;
      Height  : out Natural;
      Widest  : out Natural);
   --  Lay out the siblings First to Last, which are inline, as lines Width
   --  wide from X, Y, aligned as Align says. Height is the height of the
   --  lines, and Widest the width of the widest. When Measure, nothing is
   --  laid out: the lines are only measured, as if Width had no limit.

   function Is_Inline (C : Context; Node : Node_Id) return Boolean;
   --  Node goes in lines: it is text, an inline element or a control,
   --  unless it has display: flex.

   function Is_List_Box (C : Context; Node : Node_Id) return Boolean;
   --  Node is a <select> with a size of 2 or more.

   function Is_White (Text : String) return Boolean;
   --  Text is only spaces, tabs and line breaks.

   procedure Lay_Out_Block
     (C                 : in out Context;
      Node              : Node_Id;
      X, Y              : Integer;
      Containing_Width  : Natural;
      Containing_Height : Integer;
      Forced_Width      : Integer := No_Size;
      Forced_Height     : Integer := No_Size;
      Shrink            : Boolean := False);
   --  Lay out the element Node with its margin box's top left at X, Y, in
   --  a containing block Containing_Width wide and Containing_Height high
   --  (No_Size if that is indefinite). A Forced size is the border box's,
   --  as a flex container gives it. Shrink sizes a width that is auto to
   --  the contents, as for a control or a flex item that isn't stretched.

   function Lay_Out_Content
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural;
   --  Lay out Node's contents in its content box, at X, Y, Width wide and
   --  Height high (No_Size if that is indefinite), and return how high
   --  they are.

   function Lay_Out_Flex
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural;

   function Lay_Out_Flow
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural;

   procedure Lay_Out_Options
     (C     : in out Context;
      Node  : Node_Id;
      X, Y  : Integer;
      Width : Natural);
   --  The options of the list box Node, a line each, from X, Y.

   function Margin_Of
     (Item : Computed_Style;
      Edge : Side;
      Base : Integer)
      return Integer;
   --  The margin of Item on Edge, with a percentage of Base, and auto as 0.

   function Max_Content_Width
     (C    : in out Context;
      Node : Node_Id)
      return Natural;
   --  The width of the margin box of the element Node if its text were
   --  never wrapped. Percentages count as 0.

   procedure Next_Item
     (C     : Context;
      From  : in out Node_Id;
      First : out Node_Id;
      Last  : out Node_Id);
   --  The next item of a flex container from the child From on: an
   --  element that is shown (First = Last), or a run of text, First to
   --  Last, that isn't all spaces. First is No_Node if there is none.
   --  From is left after it.

   function Percent_Of
     (Base    : Integer;
      Percent : Css.Hundredths)
      return Integer;

   function Resolve
     (Item    : Rose.UI.Styles.Length;
      Base    : Integer;
      Default : Integer)
      return Integer;
   --  Item in pixels, with a percentage of Base. Default for auto and
   --  none, and for a percentage of a Base that is No_Size.

   procedure Set_Inline_Boxes
     (C     : in out Context;
      First : Node_Id;
      Last  : Node_Id);
   --  Give the text and inline elements among First to Last and their
   --  descendants the rectangles around their contents.

   procedure Shift
     (C      : in out Context;
      Node   : Node_Id;
      DX, DY : Integer);
   --  Move Node and its descendants by DX, DY.

   procedure Tokens
     (Text  : String;
      Pre   : Boolean;
      Visit : not null access procedure
        (Kind  : Token_Kind;
         First : Positive;
         Last  : Natural));
   --  Split Text into words and spaces, or with Pre, into lines.

   ---------------
   -- Atom_Size --
   ---------------

   procedure Atom_Size
     (C      : Context;
      Node   : Node_Id;
      Width  : out Natural;
      Height : out Natural)
   is
      Line : constant Positive := Rose.UI.Fonts.Line_Height;
      Char : constant Positive := Rose.UI.Fonts.Average_Width;
   begin
      case C.Doc.Kind (Node) is
         when Input_Element =>
            declare
               Kind : constant String :=
                 C.Doc.Attribute (Node, Type_Attribute);
            begin
               if Kind = "checkbox" or else Kind = "radio" then
                  Width := Check_Size;
                  Height := Check_Size;
               else
                  Width := Attribute_Number
                    (C, Node, Size_Attribute, Input_Columns) * Char;
                  Height := Line;
               end if;
            end;

         when Textarea_Element =>
            Width := Input_Columns * Char;
            Height := Textarea_Rows * Line;

         when Select_Element =>
            declare
               Widest : Natural := 0;
               Child  : Node_Id := C.Doc.First_Child (Node);
            begin
               while Child /= No_Node loop
                  if C.Doc.Is_Element (Child)
                    and then C.Doc.Kind (Child) = Option_Element
                  then
                     Widest := Natural'Max
                       (Widest,
                        Rose.UI.Fonts.Width
                          (Collapse (Element_Text (C, Child))));
                  end if;
                  Child := C.Doc.Next_Sibling (Child);
               end loop;

               if Is_List_Box (C, Node) then
                  Width := Widest + Scroll_Bar_Size;
                  Height := Attribute_Number (C, Node, Size_Attribute, 1)
                    * Line;
               else
                  Width := Widest + Arrow_Width;
                  Height := Line;
               end if;
            end;

         when Progress_Element =>
            Width := Progress_Width;
            Height := Line;

         when Img_Element =>
            declare
               Picture : constant Image_Size :=
                 (if Integer (Node) <= C.Images.Last_Index
                  then C.Images.Element (Positive (Node))
                  else (others => <>));
            begin
               Width := Picture.Width;
               Height := Picture.Height;
            end;

         when Canvas_Element =>
            Width := Attribute_Number
              (C, Node, Width_Attribute, Canvas_Width);
            Height := Attribute_Number
              (C, Node, Height_Attribute, Canvas_Height);

         when others =>
            Width := 0;
            Height := 0;
      end case;
   end Atom_Size;

   ----------------------
   -- Attribute_Number --
   ----------------------

   function Attribute_Number
     (C         : Context;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Default   : Natural)
      return Natural
   is
      Text   : constant String := C.Doc.Attribute (Node, Attribute);
      Result : Natural := 0;
   begin
      if Text'Length = 0 or else Text'Length > 6 then
         return Default;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Result := Result * 10 + Character'Pos (Ch) - Character'Pos ('0');
      end loop;
      return Result;
   end Attribute_Number;

   --------------
   -- Collapse --
   --------------

   function Collapse (Text : String) return String is
      Result : Unbounded_String;

      procedure Visit
        (Kind  : Token_Kind;
         First : Positive;
         Last  : Natural);

      -----------
      -- Visit --
      -----------

      procedure Visit
        (Kind  : Token_Kind;
         First : Positive;
         Last  : Natural)
      is
      begin
         if Kind = Word_Token then
            if Ada.Strings.Unbounded.Length (Result) > 0 then
               Append (Result, ' ');
            end if;
            Append (Result, Text (First .. Last));
         end if;
      end Visit;

   begin
      Tokens (Text, False, Visit'Access);
      return To_String (Result);
   end Collapse;

   -----------------------
   -- Content_Max_Width --
   -----------------------

   function Content_Max_Width
     (C    : in out Context;
      Node : Node_Id)
      return Natural
   is
      S      : constant Computed_Style := Style (C, Node);
      Result : Natural := 0;
   begin
      if S.Display = Css.Flex then
         declare
            Row   : constant Boolean := S.Flex_Direction = Css.Row;
            Gap   : constant Integer :=
              Integer'Max
                (Resolve ((if Row then S.Column_Gap else S.Row_Gap),
                          No_Size, 0),
                 0);
            From  : Node_Id := C.Doc.First_Child (Node);
            First : Node_Id;
            Last  : Node_Id;
            Count : Natural := 0;
         begin
            loop
               Next_Item (C, From, First, Last);
               exit when First = No_Node;

               declare
                  Item_Width : Natural;
                  Ignored    : Natural;
               begin
                  if C.Doc.Is_Element (First) then
                     Item_Width := Max_Content_Width (C, First);
                  else
                     Flow_Text (C, First, Last, 0, 0, 0, Css.Left, True,
                                Ignored, Item_Width);
                  end if;

                  if Row then
                     Result := Result + Item_Width
                       + (if Count > 0 then Gap else 0);
                  else
                     Result := Natural'Max (Result, Item_Width);
                  end if;
                  Count := Count + 1;
               end;
            end loop;
         end;

      elsif Is_Control (C.Doc.Kind (Node))
        and then C.Doc.Kind (Node) /= Button_Element
      then
         declare
            Ignored : Natural;
         begin
            Atom_Size (C, Node, Result, Ignored);
         end;

      else
         declare
            Child : Node_Id := C.Doc.First_Child (Node);
         begin
            while Child /= No_Node loop
               if C.Doc.Is_Element (Child)
                 and then Style (C, Child).Display = Css.None
               then
                  Child := C.Doc.Next_Sibling (Child);

               elsif Is_Inline (C, Child) then
                  declare
                     Last    : Node_Id := Child;
                     Next    : Node_Id;
                     Widest  : Natural;
                     Ignored : Natural;
                  begin
                     loop
                        Next := C.Doc.Next_Sibling (Last);
                        exit when Next = No_Node
                          or else not
                            (Is_Inline (C, Next)
                             or else Style (C, Next).Display = Css.None);
                        Last := Next;
                     end loop;

                     Flow_Text (C, Child, Last, 0, 0, 0, Css.Left, True,
                                Ignored, Widest);
                     Result := Natural'Max (Result, Widest);
                     Child := C.Doc.Next_Sibling (Last);
                  end;

               else
                  Result := Natural'Max
                    (Result, Max_Content_Width (C, Child));
                  Child := C.Doc.Next_Sibling (Child);
               end if;
            end loop;
         end;
      end if;

      return Result;
   end Content_Max_Width;

   ----------------
   -- Element_At --
   ----------------

   function Element_At
     (Doc    : Rose.UI.Documents.Document;
      Styles : Rose.UI.Styles.Style_List;
      Boxes  : Rose.UI.Boxes.Box_List;
      X, Y   : Integer)
      return Rose.UI.Documents.Node_Id
   is
      function Find
        (Node   : Node_Id;
         DX, DY : Integer;
         Clip   : Rectangle)
         return Node_Id;
      --  The element at X, Y in Node and its descendants, which are moved
      --  by DX, DY and cut to Clip.

      function Find_Last
        (Child  : Node_Id;
         DX, DY : Integer;
         Clip   : Rectangle)
         return Node_Id;
      --  The element at X, Y in Child or a sibling after it, the last of
      --  them first.

      function Visible (Node : Node_Id) return Boolean
      is (Styles.Element (Positive (Node)).Visibility = Css.Visible);

      ----------
      -- Find --
      ----------

      function Find
        (Node   : Node_Id;
         DX, DY : Integer;
         Clip   : Rectangle)
         return Node_Id
      is
         B : constant Box := Boxes (Positive (Node));
      begin
         if not B.Shown then
            return No_Node;
         end if;

         if not Doc.Is_Element (Node) then
            if Visible (Node) then
               for F of B.Fragments loop
                  if Contains
                    (Intersection (Translate (Bounds (F), DX, DY), Clip),
                     X, Y)
                  then
                     return Doc.Parent (Node);
                  end if;
               end loop;
            end if;
            return No_Node;
         end if;

         declare
            Child_Clip : Rectangle := Clip;
            Child_DX   : Integer := DX;
            Child_DY   : Integer := DY;
            Found      : Node_Id;
         begin
            if B.Clips then
               Child_Clip := Intersection
                 (Clip, Translate (Client_Box (B), DX, DY));
               Child_DX := DX - B.Scroll_X;
               Child_DY := DY - B.Scroll_Y;
            end if;

            Found := Find_Last
              (Doc.First_Child (Node), Child_DX, Child_DY, Child_Clip);
            if Found /= No_Node then
               return Found;
            end if;
         end;

         if Visible (Node)
           and then Contains
             (Intersection (Translate (B.Border_Box, DX, DY), Clip), X, Y)
         then
            return Node;
         end if;
         return No_Node;
      end Find;

      ---------------
      -- Find_Last --
      ---------------

      function Find_Last
        (Child  : Node_Id;
         DX, DY : Integer;
         Clip   : Rectangle)
         return Node_Id
      is
         Found : Node_Id;
      begin
         if Child = No_Node then
            return No_Node;
         end if;

         Found := Find_Last (Doc.Next_Sibling (Child), DX, DY, Clip);
         if Found /= No_Node then
            return Found;
         end if;
         return Find (Child, DX, DY, Clip);
      end Find_Last;

   begin
      if Doc.Root = No_Node or else Boxes.Is_Empty then
         return No_Node;
      end if;
      return Find (Doc.Root, 0, 0, Everywhere);
   end Element_At;

   ------------------
   -- Element_Text --
   ------------------

   function Element_Text (C : Context; Node : Node_Id) return String is
      Result : Unbounded_String;
      Child  : Node_Id := C.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if C.Doc.Is_Element (Child) then
            Append (Result, Element_Text (C, Child));
         else
            Append (Result, C.Doc.Text (Child));
         end if;
         Child := C.Doc.Next_Sibling (Child);
      end loop;
      return To_String (Result);
   end Element_Text;

   ------------
   -- Extent --
   ------------

   procedure Extent
     (C      : Context;
      Node   : Node_Id;
      Right  : in out Integer;
      Bottom : in out Integer)
   is
      Child : Node_Id := C.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         declare
            B : constant Box := C.Boxes (Positive (Child));
         begin
            if B.Shown then
               if C.Doc.Is_Element (Child) then
                  if not Is_Empty (B.Border_Box) then
                     Right := Integer'Max
                       (Right,
                        B.Border_Box.X + B.Border_Box.Width
                        + B.Margin (Rose.UI.Styles.Right));
                     Bottom := Integer'Max
                       (Bottom,
                        B.Border_Box.Y + B.Border_Box.Height
                        + B.Margin (Rose.UI.Styles.Bottom));
                  end if;
                  if not B.Clips then
                     Extent (C, Child, Right, Bottom);
                  end if;
               else
                  for F of B.Fragments loop
                     Right := Integer'Max (Right, F.X + F.Width);
                     Bottom := Integer'Max
                       (Bottom, F.Y + Rose.UI.Fonts.Line_Height);
                  end loop;
               end if;
            end if;
         end;
         Child := C.Doc.Next_Sibling (Child);
      end loop;
   end Extent;

   ---------------
   -- Flow_Text --
   ---------------

   procedure Flow_Text
     (C       : in out Context;
      First   : Node_Id;
      Last    : Node_Id;
      X, Y    : Integer;
      Width   : Natural;
      Align   : Text_Align_Value;
      Measure : Boolean;
      Height  : out Natural;
      Widest  : out Natural)
   is
      Limit       : constant Integer := (if Measure then Unlimited
                                         else Width);
      Space       : constant Natural := Rose.UI.Fonts.Width (" ");
      Line        : Line_Vectors.Vector;
      Line_X      : Natural := 0;
      Line_Y      : Natural := 0;
      Has_Content : Boolean := False;
      Pending     : Boolean := False;

      procedure Break_Before
        (Piece     : Natural;
         Breakable : Boolean;
         Spaced    : out Boolean);
      --  Before a piece Piece wide: start a new line if the piece can go
      --  on one and doesn't fit on this one, then add the pending space,
      --  if the line isn't empty. Spaced is True if a space was added.

      procedure Finish_Line;
      --  End the line, even if it is empty: align and centre what is on
      --  it, and start the next.

      procedure Flow (Node : Node_Id);

      procedure Place_Atom (Node : Node_Id);

      procedure Place_Word (Node : Node_Id; Text : String);

      ------------------
      -- Break_Before --
      ------------------

      procedure Break_Before
        (Piece     : Natural;
         Breakable : Boolean;
         Spaced    : out Boolean)
      is
         Gap : constant Natural := (if Pending then Space else 0);
      begin
         if Has_Content and then Breakable
           and then Line_X + Gap + Piece > Limit
         then
            Finish_Line;
         end if;

         Spaced := Has_Content and then Pending;
         if Spaced then
            Line_X := Line_X + Space;
         end if;
         Pending := False;
      end Break_Before;

      -----------------
      -- Finish_Line --
      -----------------

      procedure Finish_Line is
         Line_Height : Natural := Rose.UI.Fonts.Line_Height;
         Free        : constant Integer := Width - Line_X;
         Shift_X     : Integer := 0;
      begin
         if not Measure then
            for Item of Line loop
               if Item.Atom then
                  Line_Height := Natural'Max
                    (Line_Height, Outer_Height (C, Item.Node));
               end if;
            end loop;

            if Free > 0 then
               if Align = Css.Right then
                  Shift_X := Free;
               elsif Align = Css.Center then
                  Shift_X := Free / 2;
               end if;
            end if;

            for Item of Line loop
               if Item.Atom then
                  Shift (C, Item.Node, Shift_X,
                         (Line_Height - Outer_Height (C, Item.Node)) / 2);
               else
                  declare
                     F : Fragment renames
                       C.Boxes (Positive (Item.Node)).Fragments (Item.Index);
                  begin
                     F.X := F.X + Shift_X;
                     F.Y := F.Y
                       + (Line_Height - Rose.UI.Fonts.Line_Height) / 2;
                  end;
               end if;
            end loop;
         end if;

         Widest := Natural'Max (Widest, Line_X);
         Line_Y := Line_Y + Line_Height;
         Line_X := 0;
         Has_Content := False;
         Pending := False;
         Line.Clear;
      end Finish_Line;

      ----------
      -- Flow --
      ----------

      procedure Flow (Node : Node_Id) is
      begin
         if not C.Doc.Is_Element (Node) then
            declare
               Text : constant String := C.Doc.Text (Node);

               procedure Visit
                 (Kind  : Token_Kind;
                  First : Positive;
                  Last  : Natural);

               -----------
               -- Visit --
               -----------

               procedure Visit
                 (Kind  : Token_Kind;
                  First : Positive;
                  Last  : Natural)
               is
               begin
                  case Kind is
                     when Word_Token =>
                        Place_Word (Node, Text (First .. Last));
                     when Space_Token =>
                        Pending := True;
                     when Newline_Token =>
                        Finish_Line;
                  end case;
               end Visit;

            begin
               if not Measure then
                  C.Boxes (Positive (Node)).Fragments.Clear;
               end if;
               Tokens (Text, Style (C, Node).White_Space = Css.Pre,
                       Visit'Access);
            end;

         elsif Style (C, Node).Display = Css.None then
            null;

         elsif C.Doc.Kind (Node) = Br_Element then
            Finish_Line;

         elsif Is_Control (C.Doc.Kind (Node))
           or else not Is_Inline (C, Node)
         then
            Place_Atom (Node);

         else
            declare
               Child : Node_Id := C.Doc.First_Child (Node);
            begin
               while Child /= No_Node loop
                  Flow (Child);
                  Child := C.Doc.Next_Sibling (Child);
               end loop;
            end;
         end if;
      end Flow;

      ----------------
      -- Place_Atom --
      ----------------

      procedure Place_Atom (Node : Node_Id) is
         Spaced : Boolean;
      begin
         if Measure then
            declare
               Atom_Width : constant Natural := Max_Content_Width (C, Node);
            begin
               Break_Before (Atom_Width, True, Spaced);
               Line_X := Line_X + Atom_Width;
            end;
         else
            declare
               Old_Y      : constant Integer := Y + Line_Y;
               Atom_Width : Natural;
            begin
               Lay_Out_Block (C, Node, X, Old_Y, Width, No_Size,
                              Shrink => True);
               Atom_Width := Outer_Width (C, Node);
               Break_Before (Atom_Width, True, Spaced);
               Shift (C, Node, Line_X, Y + Line_Y - Old_Y);
               Line.Append ((Atom => True, Node => Node, Index => 0));
               Line_X := Line_X + Atom_Width;
            end;
         end if;
         Has_Content := True;
      end Place_Atom;

      ----------------
      -- Place_Word --
      ----------------

      procedure Place_Word (Node : Node_Id; Text : String) is
         Word_Width : constant Natural := Rose.UI.Fonts.Width (Text);
         Spaced     : Boolean;
      begin
         Break_Before (Word_Width, Pending, Spaced);

         if not Measure then
            declare
               Fragments : Fragment_List renames
                 C.Boxes (Positive (Node)).Fragments;
            begin
               if not Line.Is_Empty
                 and then not Line.Last_Element.Atom
                 and then Line.Last_Element.Node = Node
               then
                  declare
                     F : Fragment renames
                       Fragments (Line.Last_Element.Index);
                  begin
                     if Spaced then
                        Append (F.Text, ' ');
                     end if;
                     Append (F.Text, Text);
                     F.Width := X + Line_X + Word_Width - F.X;
                  end;
               else
                  Fragments.Append
                    ((X     => X + Line_X,
                      Y     => Y + Line_Y,
                      Width => Word_Width,
                      Text  => To_Unbounded_String (Text)));
                  Line.Append
                    ((Atom  => False,
                      Node  => Node,
                      Index => Natural (Fragments.Length)));
               end if;
            end;
         end if;

         Line_X := Line_X + Word_Width;
         Has_Content := True;
      end Place_Word;

      Node : Node_Id := First;

   begin
      Widest := 0;
      loop
         Flow (Node);
         exit when Node = Last;
         Node := C.Doc.Next_Sibling (Node);
      end loop;

      if Has_Content then
         Finish_Line;
      end if;

      Height := Line_Y;

      if not Measure then
         Set_Inline_Boxes (C, First, Last);
      end if;
   end Flow_Text;

   ---------------
   -- Is_Inline --
   ---------------

   function Is_Inline (C : Context; Node : Node_Id) return Boolean is
   begin
      if not C.Doc.Is_Element (Node) then
         return True;
      end if;

      declare
         Kind : constant Element_Kind := C.Doc.Kind (Node);
      begin
         return Style (C, Node).Display /= Css.Flex
           and then (Kind in Span_Element | B_Element | I_Element
                       | Br_Element | Label_Element
                     or else Is_Control (Kind));
      end;
   end Is_Inline;

   -----------------
   -- Is_List_Box --
   -----------------

   function Is_List_Box (C : Context; Node : Node_Id) return Boolean is
   begin
      return C.Doc.Kind (Node) = Select_Element
        and then Attribute_Number (C, Node, Size_Attribute, 1) > 1;
   end Is_List_Box;

   --------------
   -- Is_White --
   --------------

   function Is_White (Text : String) return Boolean is
   begin
      return (for all Ch of Text => Is_Space (Ch));
   end Is_White;

   -------------
   -- Lay_Out --
   -------------

   procedure Lay_Out
     (Doc    : Rose.UI.Documents.Document;
      Styles : Rose.UI.Styles.Style_List;
      Images : Image_Size_List;
      Width  : Natural;
      Height : Natural;
      Boxes  : in out Rose.UI.Boxes.Box_List)
   is
      C    : Context
        (Doc'Unchecked_Access, Styles'Unchecked_Access,
         Images'Unchecked_Access);
      Root : constant Node_Id := Doc.Root;
   begin
      C.Boxes := Box_Vectors.To_Vector
        (Box'(others => <>), Ada.Containers.Count_Type (Doc.Last_Node));

      for I in 1 .. Integer'Min (Boxes.Last_Index, C.Boxes.Last_Index) loop
         C.Boxes (I).Scroll_X := Boxes (I).Scroll_X;
         C.Boxes (I).Scroll_Y := Boxes (I).Scroll_Y;
      end loop;

      if Root /= No_Node and then Style (C, Root).Display /= Css.None then
         declare
            S : constant Computed_Style := Style (C, Root);
         begin
            Lay_Out_Block
              (C, Root, 0, 0, Width, Height,
               Forced_Height =>
                 (if S.Height.Kind = Auto
                  then Integer'Max
                    (Height - Margin_Of (S, Top, Width)
                     - Margin_Of (S, Bottom, Width), 0)
                  else No_Size));
         end;
      end if;

      Boxes.Move (C.Boxes);
   end Lay_Out;

   -------------------
   -- Lay_Out_Block --
   -------------------

   procedure Lay_Out_Block
     (C                 : in out Context;
      Node              : Node_Id;
      X, Y              : Integer;
      Containing_Width  : Natural;
      Containing_Height : Integer;
      Forced_Width      : Integer := No_Size;
      Forced_Height     : Integer := No_Size;
      Shrink            : Boolean := False)
   is
      S         : constant Computed_Style := Style (C, Node);
      List_Box  : constant Boolean := Is_List_Box (C, Node);
      Scrolls   : constant Boolean := S.Overflow = Css.Auto or else List_Box;
      Atom      : constant Boolean := Is_Control (C.Doc.Kind (Node));
      Old       : constant Box := C.Boxes (Positive (Node));
      Result    : Box;
      Margin    : Side_Pixels;
      Border    : Side_Pixels;
      Padding   : Side_Pixels;
      Width     : Integer;
      Height    : Integer;
      Content   : Natural;
      Min_H     : Integer;
      Max_H     : Integer;
   begin
      for Edge in Side loop
         Margin (Edge) := Margin_Of (S, Edge, Containing_Width);
         Border (Edge) := S.Border_Width (Edge);
         Padding (Edge) :=
           Integer'Max (Resolve (S.Padding (Edge), Containing_Width, 0), 0);
      end loop;

      Min_H := Integer'Max (Resolve (S.Min_Height, Containing_Height, 0), 0);
      Max_H := Resolve (S.Max_Height, Containing_Height, Unlimited);

      declare
         Edges_H   : constant Integer :=
           Border (Left) + Border (Right) + Padding (Left) + Padding (Right);
         Edges_V   : constant Integer :=
           Border (Top) + Border (Bottom) + Padding (Top) + Padding (Bottom);
         Available : constant Integer :=
           Integer'Max
             (Containing_Width - Margin (Left) - Margin (Right) - Edges_H,
              0);
      begin
         if Forced_Width >= 0 then
            Width := Integer'Max (Forced_Width - Edges_H, 0);
         else
            if S.Width.Kind /= Auto then
               Width :=
                 Integer'Max (Resolve (S.Width, Containing_Width, 0), 0);
            elsif Shrink or else Atom then
               Width :=
                 Integer'Min (Content_Max_Width (C, Node), Available);
            else
               Width := Available;
            end if;

            Width := Clamp
              (Width,
               Integer'Max (Resolve (S.Min_Width, Containing_Width, 0), 0),
               Resolve (S.Max_Width, Containing_Width, Unlimited));

            if not Shrink and then not Atom then
               declare
                  Free : constant Integer :=
                    Containing_Width - Width - Edges_H
                    - Margin (Left) - Margin (Right);
                  Auto_Left  : constant Boolean :=
                    S.Margin (Left).Kind = Auto;
                  Auto_Right : constant Boolean :=
                    S.Margin (Right).Kind = Auto;
               begin
                  if Free > 0 then
                     if Auto_Left and then Auto_Right then
                        Margin (Left) := Margin (Left) + Free / 2;
                        Margin (Right) := Margin (Right) + Free - Free / 2;
                     elsif Auto_Left then
                        Margin (Left) := Margin (Left) + Free;
                     elsif Auto_Right then
                        Margin (Right) := Margin (Right) + Free;
                     end if;
                  end if;
               end;
            end if;
         end if;

         if Forced_Height >= 0 then
            Height := Integer'Max (Forced_Height - Edges_V, 0);
         else
            Height := Resolve (S.Height, Containing_Height, No_Size);
            if Height /= No_Size then
               Height := Clamp (Integer'Max (Height, 0), Min_H, Max_H);
            elsif List_Box then
               Height := Attribute_Number (C, Node, Size_Attribute, 1)
                 * Rose.UI.Fonts.Line_Height;
            end if;
         end if;

         declare
            Content_X : constant Integer :=
              X + Margin (Left) + Border (Left) + Padding (Left);
            Content_Y : constant Integer :=
              Y + Margin (Top) + Border (Top) + Padding (Top);
            Limit     : constant Integer :=
              (if Height /= No_Size then Height else Max_H);
            Box_Width : constant Integer := Width + Edges_H;
         begin
            Content := Lay_Out_Content
              (C, Node, Content_X, Content_Y, Width, Height);

            if Scrolls and then Content > Limit
              and then Width > Scroll_Bar_Size
            then
               Result.Vertical_Bar := True;
               Content := Lay_Out_Content
                 (C, Node, Content_X, Content_Y,
                  Width - Scroll_Bar_Size, Height);
            end if;

            if Height = No_Size then
               Height := Clamp (Content, Min_H, Max_H);
            end if;

            Result.Shown := True;
            Result.Border_Box :=
              (X + Margin (Left), Y + Margin (Top),
               Box_Width, Height + Edges_V);
            Result.Margin := Margin;
            Result.Border := Border;
            Result.Padding := Padding;
            Result.Clips := S.Overflow /= Css.Visible or else List_Box;
         end;
      end;

      if Result.Clips then
         declare
            Inner  : constant Rectangle := Padding_Box (Result);
            Right  : Integer := Inner.X;
            Bottom : Integer := Inner.Y;
         begin
            Extent (C, Node, Right, Bottom);
            declare
               Extent_Width  : constant Integer :=
                 Right + Padding (Rose.UI.Styles.Right) - Inner.X;
               Extent_Height : constant Integer :=
                 Bottom + Padding (Rose.UI.Styles.Bottom) - Inner.Y;
            begin
               Result.Horizontal_Bar := Scrolls
                 and then Extent_Width > Client_Box (Result).Width;
               Result.Scroll_Width :=
                 Natural'Max (Extent_Width, Client_Box (Result).Width);
               Result.Scroll_Height :=
                 Natural'Max (Extent_Height, Client_Box (Result).Height);
            end;
            Result.Scroll_X :=
              Natural'Min (Old.Scroll_X, Max_Scroll_X (Result));
            Result.Scroll_Y :=
              Natural'Min (Old.Scroll_Y, Max_Scroll_Y (Result));
         end;
      end if;

      C.Boxes.Replace_Element (Positive (Node), Result);
   end Lay_Out_Block;

   ---------------------
   -- Lay_Out_Content --
   ---------------------

   function Lay_Out_Content
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural
   is
      Kind : constant Element_Kind := C.Doc.Kind (Node);
   begin
      if Style (C, Node).Display = Css.Flex then
         return Lay_Out_Flex (C, Node, X, Y, Width, Height);

      elsif Is_Control (Kind) and then Kind /= Button_Element then
         declare
            Ignored : Natural;
            Result  : Natural;
         begin
            if Is_List_Box (C, Node) then
               Lay_Out_Options (C, Node, X, Y, Width);
               declare
                  Rows  : Natural := 0;
                  Child : Node_Id := C.Doc.First_Child (Node);
               begin
                  while Child /= No_Node loop
                     if C.Boxes (Positive (Child)).Shown
                       and then C.Doc.Is_Element (Child)
                     then
                        Rows := Rows + 1;
                     end if;
                     Child := C.Doc.Next_Sibling (Child);
                  end loop;
                  return Rows * Rose.UI.Fonts.Line_Height;
               end;
            end if;

            Atom_Size (C, Node, Ignored, Result);
            return Result;
         end;

      else
         return Lay_Out_Flow (C, Node, X, Y, Width, Height);
      end if;
   end Lay_Out_Content;

   ------------------
   -- Lay_Out_Flex --
   ------------------

   function Lay_Out_Flex
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural
   is
      S         : constant Computed_Style := Style (C, Node);
      Row       : constant Boolean := S.Flex_Direction = Css.Row;
      Main_Size : constant Integer := (if Row then Width else Height);
      Gap       : constant Integer :=
        Integer'Max
          ((if Row then Resolve (S.Column_Gap, Width, 0)
            else Resolve (S.Row_Gap, Height, 0)),
           0);
      Items     : Item_Vectors.Vector;
      From      : Node_Id := C.Doc.First_Child (Node);
      First     : Node_Id;
      Last      : Node_Id;
      Ignored   : Natural;

      function Used return Integer;
      --  The main size the items take, with their margins and the gaps.

      ----------
      -- Used --
      ----------

      function Used return Integer is
         Result : Integer := 0;
      begin
         for Item of Items loop
            Result := Result + Item.Extra_Start + Item.Margin_Start
              + Item.Size + Item.Margin_End + Item.Extra_End;
         end loop;
         if not Items.Is_Empty then
            Result := Result + Gap * (Integer (Items.Length) - 1);
         end if;
         return Result;
      end Used;

   begin
      --  The items, and their sizes before flexing

      loop
         Next_Item (C, From, First, Last);
         exit when First = No_Node;

         declare
            Item : Flex_Item;
         begin
            Item.First := First;
            Item.Last := Last;
            Item.Anonymous := not C.Doc.Is_Element (First);
            Item.Align := S.Align_Items;
            Item.Shrink := 100;

            if Item.Anonymous then
               if Row then
                  Flow_Text (C, First, Last, X, Y, Width, S.Text_Align,
                             True, Ignored, Item.Base);
               else
                  Flow_Text (C, First, Last, X, Y, Width, S.Text_Align,
                             False, Item.Base, Ignored);
               end if;

            else
               declare
                  IS_Style : constant Computed_Style := Style (C, First);
                  Start_Edge : constant Side := (if Row then Left else Top);
                  End_Edge   : constant Side :=
                    (if Row then Right else Bottom);
                  Edges      : constant Integer :=
                    IS_Style.Border_Width (Start_Edge)
                    + IS_Style.Border_Width (End_Edge)
                    + Integer'Max
                        (Resolve (IS_Style.Padding (Start_Edge), Width, 0),
                         0)
                    + Integer'Max
                        (Resolve (IS_Style.Padding (End_Edge), Width, 0), 0);
               begin
                  if IS_Style.Align_Self /= Css.Auto then
                     Item.Align := IS_Style.Align_Self;
                  end if;
                  Item.Grow := IS_Style.Flex_Grow;
                  Item.Shrink := IS_Style.Flex_Shrink;
                  Item.Auto_Start :=
                    IS_Style.Margin (Start_Edge).Kind = Auto;
                  Item.Auto_End := IS_Style.Margin (End_Edge).Kind = Auto;
                  Item.Margin_Start := Margin_Of (IS_Style, Start_Edge, Width);
                  Item.Margin_End := Margin_Of (IS_Style, End_Edge, Width);

                  if Row then
                     if IS_Style.Flex_Basis.Kind in Pixels | Percentage then
                        Item.Base :=
                          Resolve (IS_Style.Flex_Basis, Width, 0) + Edges;
                     elsif IS_Style.Width.Kind /= Auto then
                        Item.Base := Resolve (IS_Style.Width, Width, 0)
                          + Edges;
                     else
                        Item.Base := Max_Content_Width (C, First)
                          - Item.Margin_Start - Item.Margin_End;
                     end if;
                     Item.Low :=
                       Integer'Max (Resolve (IS_Style.Min_Width, Width, 0), 0)
                       + Edges;
                     Item.High :=
                       (if IS_Style.Max_Width.Kind = None then Unlimited
                        else Resolve (IS_Style.Max_Width, Width, Unlimited)
                             + Edges);
                  else
                     if Item.Align = Css.Stretch
                       and then IS_Style.Width.Kind = Auto
                     then
                        Item.Cross_Width := Integer'Max
                          (Width - Margin_Of (IS_Style, Left, Width)
                           - Margin_Of (IS_Style, Right, Width), 0);
                     end if;

                     if IS_Style.Flex_Basis.Kind = Pixels
                       or else (IS_Style.Flex_Basis.Kind = Percentage
                                and then Height /= No_Size)
                     then
                        Item.Base :=
                          Resolve (IS_Style.Flex_Basis, Height, 0) + Edges;
                     elsif IS_Style.Height.Kind = Pixels
                       or else (IS_Style.Height.Kind = Percentage
                                and then Height /= No_Size)
                     then
                        Item.Base :=
                          Resolve (IS_Style.Height, Height, 0) + Edges;
                     else
                        Lay_Out_Block
                          (C, First, X, Y, Width, Height,
                           Forced_Width => Item.Cross_Width,
                           Shrink       => Item.Cross_Width = No_Size);
                        Item.Base :=
                          C.Boxes (Positive (First)).Border_Box.Height;
                     end if;
                     Item.Low :=
                       Integer'Max
                         (Resolve (IS_Style.Min_Height, Height, 0), 0)
                       + Edges;
                     Item.High :=
                       (if IS_Style.Max_Height.Kind = None then Unlimited
                        else Resolve (IS_Style.Max_Height, Height, Unlimited)
                             + Edges);
                  end if;
               end;
            end if;

            Item.Base := Integer'Max (Item.Base, 0);
            Item.Size := Clamp (Item.Base, Item.Low, Item.High);
            Items.Append (Item);
         end;
      end loop;

      if Items.Is_Empty then
         return (if Main_Size /= No_Size and then not Row then Main_Size
                 else 0);
      end if;

      --  Flexing: grow into the free space, or shrink to fit

      if Main_Size /= No_Size then
         declare
            Free : constant Integer := Main_Size - Used;
         begin
            if Free > 0 then
               declare
                  Total : Long_Long_Integer := 0;
                  Given : Integer := 0;
                  Last_Growing : Natural := 0;
               begin
                  for I in 1 .. Items.Last_Index loop
                     if not Items (I).Anonymous and then Items (I).Grow > 0
                     then
                        Total := Total + Long_Long_Integer (Items (I).Grow);
                        Last_Growing := I;
                     end if;
                  end loop;

                  for I in 1 .. Last_Growing loop
                     if not Items (I).Anonymous and then Items (I).Grow > 0
                     then
                        declare
                           Share : constant Integer :=
                             (if I = Last_Growing then Free - Given
                              else Integer
                                (Long_Long_Integer (Free)
                                 * Long_Long_Integer (Items (I).Grow)
                                 / Total));
                        begin
                           Given := Given + Share;
                           Items (I).Size := Clamp
                             (Items (I).Size + Share,
                              Items (I).Low, Items (I).High);
                        end;
                     end if;
                  end loop;
               end;

            elsif Free < 0 then
               declare
                  Total : Long_Long_Integer := 0;
                  Taken : Integer := 0;
                  Last_Shrinking : Natural := 0;
               begin
                  for I in 1 .. Items.Last_Index loop
                     if Items (I).Shrink > 0 and then Items (I).Base > 0 then
                        Total := Total
                          + Long_Long_Integer (Items (I).Shrink)
                            * Long_Long_Integer (Items (I).Base);
                        Last_Shrinking := I;
                     end if;
                  end loop;

                  for I in 1 .. Last_Shrinking loop
                     if Items (I).Shrink > 0 and then Items (I).Base > 0 then
                        declare
                           Cut : constant Integer :=
                             (if I = Last_Shrinking then -Free - Taken
                              else Integer
                                (Long_Long_Integer (-Free)
                                 * Long_Long_Integer (Items (I).Shrink)
                                 * Long_Long_Integer (Items (I).Base)
                                 / Total));
                        begin
                           Taken := Taken + Cut;
                           Items (I).Size := Clamp
                             (Items (I).Size - Cut,
                              Items (I).Low, Items (I).High);
                        end;
                     end if;
                  end loop;
               end;
            end if;
         end;
      end if;

      --  Justifying: auto margins take the free space first

      declare
         Free       : constant Integer :=
           (if Main_Size /= No_Size then Main_Size - Used else 0);
         Count      : constant Integer := Integer (Items.Length);
         Auto_Count : Natural := 0;
         Start      : Integer := 0;
         Between    : Integer := 0;
         Position   : Integer;
         Cross_Line : Integer := 0;
      begin
         for Item of Items loop
            Auto_Count := Auto_Count + Boolean'Pos (Item.Auto_Start)
              + Boolean'Pos (Item.Auto_End);
         end loop;

         if Free > 0 and then Auto_Count > 0 then
            declare
               Each   : constant Integer := Free / Auto_Count;
               Extra  : Integer := Free - Each * Auto_Count;
            begin
               for Item of Items loop
                  if Item.Auto_Start then
                     Item.Extra_Start := Each + Extra;
                     Extra := 0;
                  end if;
                  if Item.Auto_End then
                     Item.Extra_End := Each + Extra;
                     Extra := 0;
                  end if;
               end loop;
            end;

         elsif Free > 0 then
            case S.Justify_Content is
               when Css.Flex_End =>
                  Start := Free;
               when Css.Center =>
                  Start := Free / 2;
               when Css.Space_Between =>
                  if Count > 1 then
                     Between := Free / (Count - 1);
                  end if;
               when Css.Space_Around =>
                  Between := Free / Count;
                  Start := Between / 2;
               when Css.Space_Evenly =>
                  Between := Free / (Count + 1);
                  Start := Between;
               when others =>
                  null;
            end case;
         end if;

         --  Placing each item on the main axis

         Position := (if Row then X else Y) + Start;
         for Item of Items loop
            Item.Position := Position + Item.Extra_Start;
            if Item.Anonymous then
               declare
                  Text_Height : Natural;
               begin
                  if Row then
                     Flow_Text (C, Item.First, Item.Last, Item.Position, Y,
                                Item.Size, S.Text_Align, False,
                                Text_Height, Ignored);
                     Cross_Line := Integer'Max (Cross_Line, Text_Height);
                  else
                     Flow_Text (C, Item.First, Item.Last, X, Item.Position,
                                Width, S.Text_Align, False,
                                Text_Height, Ignored);
                     Item.Size := Text_Height;
                  end if;
               end;
            elsif Row then
               Lay_Out_Block (C, Item.First, Item.Position, Y, Width,
                              Height, Forced_Width => Item.Size);
               Cross_Line :=
                 Integer'Max (Cross_Line, Outer_Height (C, Item.First));
            else
               Lay_Out_Block (C, Item.First, X, Item.Position, Width,
                              Height,
                              Forced_Width  => Item.Cross_Width,
                              Forced_Height => Item.Size,
                              Shrink        => Item.Cross_Width = No_Size);
            end if;
            Position := Item.Position + Item.Margin_Start + Item.Size
              + Item.Margin_End + Item.Extra_End + Gap + Between;
         end loop;

         --  Aligning each item on the cross axis

         if Row then
            if Height /= No_Size then
               Cross_Line := Height;
            end if;

            for Item of Items loop
               if Item.Anonymous then
                  if Item.Align in Css.Flex_End | Css.Center then
                     declare
                        Lines : Natural := 0;
                        Node  : Node_Id := Item.First;
                     begin
                        loop
                           for F of C.Boxes (Positive (Node)).Fragments loop
                              Lines := Natural'Max
                                (Lines,
                                 F.Y + Rose.UI.Fonts.Line_Height - Y);
                           end loop;
                           exit when Node = Item.Last;
                           Node := C.Doc.Next_Sibling (Node);
                        end loop;

                        Node := Item.First;
                        loop
                           Shift (C, Node, 0,
                                  (if Item.Align = Css.Flex_End
                                   then Cross_Line - Lines
                                   else (Cross_Line - Lines) / 2));
                           exit when Node = Item.Last;
                           Node := C.Doc.Next_Sibling (Node);
                        end loop;
                     end;
                  end if;
               else
                  declare
                     Outer : constant Integer :=
                       Outer_Height (C, Item.First);
                     B     : constant Box := C.Boxes (Positive (Item.First));
                  begin
                     case Item.Align is
                        when Css.Stretch =>
                           if Style (C, Item.First).Height.Kind = Auto
                             and then Outer /= Cross_Line
                           then
                              Lay_Out_Block
                                (C, Item.First, Item.Position, Y, Width,
                                 Height,
                                 Forced_Width  => Item.Size,
                                 Forced_Height =>
                                   Integer'Max
                                     (Cross_Line - B.Margin (Top)
                                      - B.Margin (Bottom), 0));
                           end if;
                        when Css.Flex_End =>
                           Shift (C, Item.First, 0, Cross_Line - Outer);
                        when Css.Center =>
                           Shift (C, Item.First, 0, (Cross_Line - Outer) / 2);
                        when others =>
                           null;
                     end case;
                  end;
               end if;
            end loop;
            return Cross_Line;

         else
            for Item of Items loop
               if not Item.Anonymous then
                  declare
                     Outer : constant Integer := Outer_Width (C, Item.First);
                  begin
                     case Item.Align is
                        when Css.Flex_End =>
                           Shift (C, Item.First, Width - Outer, 0);
                        when Css.Center =>
                           Shift (C, Item.First, (Width - Outer) / 2, 0);
                        when others =>
                           null;
                     end case;
                  end;
               end if;
            end loop;

            if Height /= No_Size then
               return Height;
            else
               return Position - Gap - Between - Y;
            end if;
         end if;
      end;
   end Lay_Out_Flex;

   ------------------
   -- Lay_Out_Flow --
   ------------------

   function Lay_Out_Flow
     (C      : in out Context;
      Node   : Node_Id;
      X, Y   : Integer;
      Width  : Natural;
      Height : Integer)
      return Natural
   is
      Align    : constant Text_Align_Value := Style (C, Node).Text_Align;
      Position : Integer := Y;
      Child    : Node_Id := C.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if C.Doc.Is_Element (Child)
           and then Style (C, Child).Display = Css.None
         then
            Child := C.Doc.Next_Sibling (Child);

         elsif Is_Inline (C, Child) then
            declare
               Last        : Node_Id := Child;
               Next        : Node_Id;
               Text_Height : Natural;
               Ignored     : Natural;
            begin
               loop
                  Next := C.Doc.Next_Sibling (Last);
                  exit when Next = No_Node
                    or else not
                      (Is_Inline (C, Next)
                       or else Style (C, Next).Display = Css.None);
                  Last := Next;
               end loop;

               Flow_Text (C, Child, Last, X, Position, Width, Align, False,
                          Text_Height, Ignored);
               Position := Position + Text_Height;
               Child := C.Doc.Next_Sibling (Last);
            end;

         else
            Lay_Out_Block (C, Child, X, Position, Width, Height);
            Position := Position + Outer_Height (C, Child);
            Child := C.Doc.Next_Sibling (Child);
         end if;
      end loop;

      return Position - Y;
   end Lay_Out_Flow;

   ---------------------
   -- Lay_Out_Options --
   ---------------------

   procedure Lay_Out_Options
     (C     : in out Context;
      Node  : Node_Id;
      X, Y  : Integer;
      Width : Natural)
   is
      Line  : constant Positive := Rose.UI.Fonts.Line_Height;
      Row   : Natural := 0;
      Child : Node_Id := C.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if C.Doc.Is_Element (Child)
           and then C.Doc.Kind (Child) = Option_Element
           and then Style (C, Child).Display /= Css.None
         then
            declare
               Top    : constant Integer := Y + Row * Line;
               Option : Box;
               Text   : constant Node_Id := C.Doc.First_Child (Child);
            begin
               Option.Shown := True;
               Option.Border_Box := (X, Top, Width, Line);
               C.Boxes.Replace_Element (Positive (Child), Option);

               if Text /= No_Node and then not C.Doc.Is_Element (Text) then
                  declare
                     Shown : constant String :=
                       Collapse (Element_Text (C, Child));
                     Item  : Box;
                  begin
                     Item.Shown := True;
                     Item.Fragments.Append
                       ((X     => X,
                         Y     => Top,
                         Width => Rose.UI.Fonts.Width (Shown),
                         Text  => To_Unbounded_String (Shown)));
                     Item.Border_Box := Bounds (Item.Fragments (1));
                     C.Boxes.Replace_Element (Positive (Text), Item);
                  end;
               end if;
            end;
            Row := Row + 1;
         end if;
         Child := C.Doc.Next_Sibling (Child);
      end loop;
   end Lay_Out_Options;

   ---------------
   -- Margin_Of --
   ---------------

   function Margin_Of
     (Item : Computed_Style;
      Edge : Side;
      Base : Integer)
      return Integer
   is
   begin
      return (if Item.Margin (Edge).Kind = Auto then 0
              else Resolve (Item.Margin (Edge), Base, 0));
   end Margin_Of;

   -----------------------
   -- Max_Content_Width --
   -----------------------

   function Max_Content_Width
     (C    : in out Context;
      Node : Node_Id)
      return Natural
   is
      S      : constant Computed_Style := Style (C, Node);
      Edges  : Integer := 0;
      Result : Integer;
   begin
      if S.Display = Css.None then
         return 0;
      end if;

      for Edge of Side_Array'(Left, Right) loop
         Edges := Edges + S.Border_Width (Edge)
           + Integer'Max (Resolve (S.Padding (Edge), No_Size, 0), 0)
           + Margin_Of (S, Edge, No_Size);
      end loop;

      if S.Width.Kind = Pixels then
         Result := S.Width.Size;
      else
         Result := Content_Max_Width (C, Node);
      end if;

      Result := Clamp
        (Result,
         Integer'Max (Resolve (S.Min_Width, No_Size, 0), 0),
         Resolve (S.Max_Width, No_Size, Unlimited));
      return Natural'Max (Result + Edges, 0);
   end Max_Content_Width;

   ---------------
   -- Next_Item --
   ---------------

   procedure Next_Item
     (C     : Context;
      From  : in out Node_Id;
      First : out Node_Id;
      Last  : out Node_Id)
   is
   begin
      First := No_Node;
      Last := No_Node;
      while From /= No_Node loop
         if C.Doc.Is_Element (From) then
            if Style (C, From).Display /= Css.None then
               First := From;
               Last := From;
               From := C.Doc.Next_Sibling (From);
               return;
            end if;
            From := C.Doc.Next_Sibling (From);
         else
            declare
               Start     : constant Node_Id := From;
               All_White : Boolean := True;
            begin
               while From /= No_Node and then not C.Doc.Is_Element (From)
               loop
                  All_White := All_White and then Is_White (C.Doc.Text (From));
                  Last := From;
                  From := C.Doc.Next_Sibling (From);
               end loop;

               if not All_White then
                  First := Start;
                  return;
               end if;
               Last := No_Node;
            end;
         end if;
      end loop;
   end Next_Item;

   ----------------
   -- Percent_Of --
   ----------------

   function Percent_Of
     (Base    : Integer;
      Percent : Css.Hundredths)
      return Integer
   is
      Product : constant Long_Long_Integer :=
        Long_Long_Integer (Base) * Long_Long_Integer (Percent);
   begin
      --  Percent is in hundredths of a percent, so Product is in ten
      --  thousandths of a pixel. Round halves away from zero.

      if Product >= 0 then
         return Integer ((Product + 5_000) / 10_000);
      else
         return -Integer ((5_000 - Product) / 10_000);
      end if;
   end Percent_Of;

   -------------
   -- Resolve --
   -------------

   function Resolve
     (Item    : Rose.UI.Styles.Length;
      Base    : Integer;
      Default : Integer)
      return Integer
   is
   begin
      case Item.Kind is
         when Pixels =>
            return Item.Size;
         when Percentage =>
            return (if Base >= 0 then Percent_Of (Base, Item.Percent)
                    else Default);
         when Auto | None =>
            return Default;
      end case;
   end Resolve;

   ----------------
   -- Screen_Box --
   ----------------

   function Screen_Box
     (Doc   : Rose.UI.Documents.Document;
      Boxes : Rose.UI.Boxes.Box_List;
      Node  : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Rectangle
   is
      Result   : Rectangle;
      Ancestor : Node_Id;
   begin
      if Node = No_Node or else Integer (Node) > Boxes.Last_Index
        or else not Boxes (Positive (Node)).Shown
      then
         return Empty;
      end if;

      Result := Boxes (Positive (Node)).Border_Box;
      Ancestor := Doc.Parent (Node);
      while Ancestor /= No_Node loop
         declare
            B : constant Box := Boxes (Positive (Ancestor));
         begin
            if B.Clips then
               Result := Intersection
                 (Translate (Result, -B.Scroll_X, -B.Scroll_Y),
                  Client_Box (B));
            end if;
         end;
         Ancestor := Doc.Parent (Ancestor);
      end loop;
      return Result;
   end Screen_Box;

   -------------------
   -- Scroll_Offset --
   -------------------

   procedure Scroll_Offset
     (Doc    : Rose.UI.Documents.Document;
      Boxes  : Rose.UI.Boxes.Box_List;
      Node   : Rose.UI.Documents.Node_Id;
      DX, DY : out Integer)
   is
      Ancestor : Node_Id := Doc.Parent (Node);
   begin
      DX := 0;
      DY := 0;
      while Ancestor /= No_Node
        and then Integer (Ancestor) <= Boxes.Last_Index
      loop
         if Boxes (Positive (Ancestor)).Clips then
            DX := DX - Boxes (Positive (Ancestor)).Scroll_X;
            DY := DY - Boxes (Positive (Ancestor)).Scroll_Y;
         end if;
         Ancestor := Doc.Parent (Ancestor);
      end loop;
   end Scroll_Offset;

   ---------------
   -- Scroll_To --
   ---------------

   procedure Scroll_To
     (Boxes : in out Rose.UI.Boxes.Box_List;
      Node  : Rose.UI.Documents.Node_Id;
      X, Y  : Integer)
   is
      B : Box renames Boxes (Positive (Node));
   begin
      B.Scroll_X := Clamp (X, 0, Max_Scroll_X (B));
      B.Scroll_Y := Clamp (Y, 0, Max_Scroll_Y (B));
   end Scroll_To;

   ----------------------
   -- Set_Inline_Boxes --
   ----------------------

   procedure Set_Inline_Boxes
     (C     : in out Context;
      First : Node_Id;
      Last  : Node_Id)
   is
      function Inline_Box (Node : Node_Id) return Rectangle;
      --  Set Node's rectangle, if it is text or an inline element, and
      --  return it.

      ----------------
      -- Inline_Box --
      ----------------

      function Inline_Box (Node : Node_Id) return Rectangle is
         B      : Box renames C.Boxes (Positive (Node));
         Result : Rectangle := Empty;
      begin
         if not C.Doc.Is_Element (Node) then
            for F of B.Fragments loop
               Result := Union (Result, Bounds (F));
            end loop;
            B.Shown := True;
            B.Border_Box := Result;
            return Result;

         elsif Style (C, Node).Display = Css.None then
            return Empty;

         elsif Is_Control (C.Doc.Kind (Node))
           or else not Is_Inline (C, Node)
         then
            return B.Border_Box;

         else
            declare
               Child : Node_Id := C.Doc.First_Child (Node);
            begin
               while Child /= No_Node loop
                  Result := Union (Result, Inline_Box (Child));
                  Child := C.Doc.Next_Sibling (Child);
               end loop;
            end;
            B.Shown := True;
            B.Border_Box := Result;
            return Result;
         end if;
      end Inline_Box;

      Node    : Node_Id := First;
      Ignored : Rectangle;
   begin
      loop
         Ignored := Inline_Box (Node);
         exit when Node = Last;
         Node := C.Doc.Next_Sibling (Node);
      end loop;
   end Set_Inline_Boxes;

   -----------
   -- Shift --
   -----------

   procedure Shift
     (C      : in out Context;
      Node   : Node_Id;
      DX, DY : Integer)
   is
      Child : Node_Id;
   begin
      if DX = 0 and then DY = 0 then
         return;
      end if;

      declare
         B : Box renames C.Boxes (Positive (Node));
      begin
         B.Border_Box := Translate (B.Border_Box, DX, DY);
         for F of B.Fragments loop
            F.X := F.X + DX;
            F.Y := F.Y + DY;
         end loop;
      end;

      Child := C.Doc.First_Child (Node);
      while Child /= No_Node loop
         Shift (C, Child, DX, DY);
         Child := C.Doc.Next_Sibling (Child);
      end loop;
   end Shift;

   ------------
   -- Tokens --
   ------------

   procedure Tokens
     (Text  : String;
      Pre   : Boolean;
      Visit : not null access procedure
        (Kind  : Token_Kind;
         First : Positive;
         Last  : Natural))
   is
      I : Positive := Text'First;
      J : Natural;
   begin
      while I <= Text'Last loop
         if Pre then
            if Text (I) = ASCII.LF then
               Visit (Newline_Token, I, I - 1);
               I := I + 1;
            elsif Text (I) = ASCII.CR then
               I := I + 1;
            else
               J := I;
               while J < Text'Last
                 and then Text (J + 1) not in ASCII.LF | ASCII.CR
               loop
                  J := J + 1;
               end loop;
               Visit (Word_Token, I, J);
               I := J + 1;
            end if;
         else
            J := I;
            if Is_Space (Text (I)) then
               while J < Text'Last and then Is_Space (Text (J + 1)) loop
                  J := J + 1;
               end loop;
               Visit (Space_Token, I, J);
            else
               while J < Text'Last and then not Is_Space (Text (J + 1)) loop
                  J := J + 1;
               end loop;
               Visit (Word_Token, I, J);
            end if;
            I := J + 1;
         end if;
      end loop;
   end Tokens;

end Rose.UI.Layout;
