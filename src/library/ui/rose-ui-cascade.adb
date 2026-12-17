with Ada.Strings.Unbounded;

package body Rose.UI.Cascade is

   use Rose.UI.Css;
   use Rose.UI.Documents;
   use Rose.UI.Styles;

   type Colour_Target is (Border_Top, Border_Right, Border_Bottom,
                          Border_Left, Background);
   type Current_Colours is array (Colour_Target) of Boolean;
   --  The colours that are currentcolor, resolved once color is known.

   procedure Apply
     (Style   : in out Computed_Style;
      Current : in out Current_Colours;
      Parent  : Computed_Style;
      Item    : Declaration);
   --  Set the property of Item in Style.

   procedure Apply_Rules
     (Doc     : Document;
      States  : State_List;
      Sheet   : Stylesheet;
      Node    : Node_Id;
      Style   : in out Computed_Style;
      Current : in out Current_Colours;
      Parent  : Computed_Style);
   --  Apply the declarations of the rules of Sheet that match Node, in
   --  order of specificity, and of the same specificity in source order.

   function Compound_Matches
     (Doc    : Document;
      States : State_List;
      Part   : Compound_Selector;
      Node   : Node_Id)
      return Boolean;
   --  True if the element Node is what Part says.

   function Match_From
     (Doc    : Document;
      States : State_List;
      Match  : Selector;
      Index  : Positive;
      Node   : Node_Id)
      return Boolean;
   --  True if Match (1 .. Index) matches with Match (Index) at Node.

   function To_Length (Item : Value) return Length;
   --  A length, percentage, auto or none as a computed length.

   -----------
   -- Apply --
   -----------

   procedure Apply
     (Style   : in out Computed_Style;
      Current : in out Current_Colours;
      Parent  : Computed_Style;
      Item    : Declaration)
   is
      V : constant Value := Item.Item;

      function Word return Keyword is (V.Word);

      function Shade (Target : Colour_Target) return Colour;
      --  V as a colour; if it is currentcolor, note that Target is.

      -----------
      -- Shade --
      -----------

      function Shade (Target : Colour_Target) return Colour is
      begin
         if V.Kind = Keyword_Value then
            Current (Target) := True;
            return Black;
         else
            Current (Target) := False;
            return V.Shade;
         end if;
      end Shade;

   begin
      case Item.Name is
         when Width            => Style.Width := To_Length (V);
         when Height           => Style.Height := To_Length (V);
         when Min_Width        => Style.Min_Width := To_Length (V);
         when Min_Height       => Style.Min_Height := To_Length (V);
         when Max_Width        => Style.Max_Width := To_Length (V);
         when Max_Height       => Style.Max_Height := To_Length (V);
         when Margin_Top       => Style.Margin (Top) := To_Length (V);
         when Margin_Right     => Style.Margin (Right) := To_Length (V);
         when Margin_Bottom    => Style.Margin (Bottom) := To_Length (V);
         when Margin_Left      => Style.Margin (Left) := To_Length (V);
         when Padding_Top      => Style.Padding (Top) := To_Length (V);
         when Padding_Right    => Style.Padding (Right) := To_Length (V);
         when Padding_Bottom   => Style.Padding (Bottom) := To_Length (V);
         when Padding_Left     => Style.Padding (Left) := To_Length (V);
         when Border_Top_Width =>
            Style.Border_Width (Top) := To_Pixels (V.Amount);
         when Border_Right_Width =>
            Style.Border_Width (Right) := To_Pixels (V.Amount);
         when Border_Bottom_Width =>
            Style.Border_Width (Bottom) := To_Pixels (V.Amount);
         when Border_Left_Width =>
            Style.Border_Width (Left) := To_Pixels (V.Amount);
         when Border_Top_Style    => Style.Border_Style (Top) := Word;
         when Border_Right_Style  => Style.Border_Style (Right) := Word;
         when Border_Bottom_Style => Style.Border_Style (Bottom) := Word;
         when Border_Left_Style   => Style.Border_Style (Left) := Word;
         when Border_Top_Color    =>
            Style.Border_Color (Top) := Shade (Border_Top);
         when Border_Right_Color  =>
            Style.Border_Color (Right) := Shade (Border_Right);
         when Border_Bottom_Color =>
            Style.Border_Color (Bottom) := Shade (Border_Bottom);
         when Border_Left_Color   =>
            Style.Border_Color (Left) := Shade (Border_Left);
         when Display          => Style.Display := Word;
         when Flex_Direction   => Style.Flex_Direction := Word;
         when Justify_Content  => Style.Justify_Content := Word;
         when Align_Items      => Style.Align_Items := Word;
         when Align_Self       => Style.Align_Self := Word;
         when Flex_Grow        => Style.Flex_Grow := V.Amount;
         when Flex_Shrink      => Style.Flex_Shrink := V.Amount;
         when Flex_Basis       => Style.Flex_Basis := To_Length (V);
         when Row_Gap          => Style.Row_Gap := To_Length (V);
         when Column_Gap       => Style.Column_Gap := To_Length (V);
         when Overflow         => Style.Overflow := Word;
         when Color            =>
            --  color: currentcolor is the parent's color.
            Style.Color :=
              (if V.Kind = Keyword_Value then Parent.Color else V.Shade);
         when Background_Color =>
            Style.Background_Color := Shade (Background);
         when Font_Family | Font_Size =>
            --  One font, until there are more (ADR 0066, section 7).
            null;
         when Font_Weight      => Style.Font_Weight := Word;
         when Font_Style       => Style.Font_Style := Word;
         when Text_Align       => Style.Text_Align := Word;
         when White_Space      => Style.White_Space := Word;
         when Css.Cursor       => Style.Cursor := Word;
         when Visibility       => Style.Visibility := Word;
      end case;
   end Apply;

   -----------------
   -- Apply_Rules --
   -----------------

   procedure Apply_Rules
     (Doc     : Document;
      States  : State_List;
      Sheet   : Stylesheet;
      Node    : Node_Id;
      Style   : in out Computed_Style;
      Current : in out Current_Colours;
      Parent  : Computed_Style)
   is
      Matching : array (1 .. Natural (Sheet.Length)) of Positive :=
        (others => 1);
      Count    : Natural := 0;
   begin
      --  The matching rules, by insertion into specificity order, so that
      --  rules of the same specificity keep their source order.

      for Index in 1 .. Sheet.Last_Index loop
         if Matches (Doc, States, Sheet (Index).Match, Node) then
            declare
               Weight : constant Specificity := Sheet (Index).Weight;
               Place  : Positive := Count + 1;
            begin
               while Place > 1
                 and then Weight < Sheet (Matching (Place - 1)).Weight
               loop
                  Matching (Place) := Matching (Place - 1);
                  Place := Place - 1;
               end loop;
               Matching (Place) := Index;
               Count := Count + 1;
            end;
         end if;
      end loop;

      for Index of Matching (1 .. Count) loop
         for Item of Sheet (Index).Declarations loop
            Apply (Style, Current, Parent, Item);
         end loop;
      end loop;
   end Apply_Rules;

   ----------------------
   -- Compound_Matches --
   ----------------------

   function Compound_Matches
     (Doc    : Document;
      States : State_List;
      Part   : Compound_Selector;
      Node   : Node_Id)
      return Boolean
   is
   begin
      if not Doc.Is_Element (Node) then
         return False;
      end if;

      if not Part.Any_Element and then Doc.Kind (Node) /= Part.Element then
         return False;
      end if;

      if Ada.Strings.Unbounded.Length (Part.Id) > 0
        and then (not Doc.Has_Attribute (Node, Id_Attribute)
                  or else Doc.Attribute (Node, Id_Attribute)
                    /= Ada.Strings.Unbounded.To_String (Part.Id))
      then
         return False;
      end if;

      for Class of Part.Classes loop
         if not Doc.Has_Class (Node, Class) then
            return False;
         end if;
      end loop;

      for State in Pseudo_Class loop
         if Part.Pseudo (State)
           and then not States (Positive (Node)) (State)
         then
            return False;
         end if;
      end loop;

      return True;
   end Compound_Matches;

   -------------
   -- Compute --
   -------------

   function Compute
     (Doc          : Rose.UI.Documents.Document;
      States       : State_List;
      Defaults     : Rose.UI.Css.Stylesheet;
      Author       : Rose.UI.Css.Stylesheet;
      Inline       : Rose.UI.Css.Declaration_List;
      Node         : Rose.UI.Documents.Node_Id;
      Parent_Style : Rose.UI.Styles.Computed_Style)
      return Rose.UI.Styles.Computed_Style
   is
      Style   : Computed_Style := Inherit (Parent_Style);
      Current : Current_Colours := (others => False);
   begin
      --  CSS's initial border colour is currentcolor.

      Current (Border_Top .. Border_Left) := (others => True);

      Apply_Rules (Doc, States, Defaults, Node, Style, Current,
                   Parent_Style);

      if Doc.Has_Attribute (Node, Hidden_Attribute) then
         Style.Display := None;
      end if;

      Apply_Rules (Doc, States, Author, Node, Style, Current, Parent_Style);

      for Item of Inline loop
         Apply (Style, Current, Parent_Style, Item);
      end loop;

      for S in Side loop
         if Current (Colour_Target'Val (Side'Pos (S))) then
            Style.Border_Color (S) := Style.Color;
         end if;
         if Style.Border_Style (S) = None then
            Style.Border_Width (S) := 0;
         end if;
      end loop;

      if Current (Background) then
         Style.Background_Color := Style.Color;
      end if;

      return Style;
   end Compute;

   ----------------
   -- Match_From --
   ----------------

   function Match_From
     (Doc    : Document;
      States : State_List;
      Match  : Selector;
      Index  : Positive;
      Node   : Node_Id)
      return Boolean
   is
   begin
      if not Compound_Matches (Doc, States, Match (Index), Node) then
         return False;
      elsif Index = 1 then
         return True;
      end if;

      declare
         Ancestor : Node_Id := Doc.Parent (Node);
      begin
         case Match (Index).Relation is
            when Child =>
               return Ancestor /= No_Node
                 and then Match_From (Doc, States, Match, Index - 1,
                                      Ancestor);
            when Descendant =>
               while Ancestor /= No_Node loop
                  if Match_From (Doc, States, Match, Index - 1, Ancestor)
                  then
                     return True;
                  end if;
                  Ancestor := Doc.Parent (Ancestor);
               end loop;
               return False;
         end case;
      end;
   end Match_From;

   -------------
   -- Matches --
   -------------

   function Matches
     (Doc     : Rose.UI.Documents.Document;
      States  : State_List;
      Match   : Rose.UI.Css.Selector;
      Node    : Rose.UI.Documents.Node_Id)
      return Boolean
   is
   begin
      return not Match.Is_Empty
        and then Match_From (Doc, States, Match, Match.Last_Index, Node);
   end Matches;

   ---------------
   -- To_Length --
   ---------------

   function To_Length (Item : Value) return Length is
   begin
      case Item.Kind is
         when Length_Value =>
            return (Pixels, To_Pixels (Item.Amount));
         when Percentage_Value =>
            return (Percentage, Item.Amount);
         when Keyword_Value =>
            return (if Item.Word = None then No_Length else Auto_Length);
         when Number_Value | Colour_Value =>
            raise Program_Error with "not a length: " & Image (Item);
      end case;
   end To_Length;

end Rose.UI.Cascade;
