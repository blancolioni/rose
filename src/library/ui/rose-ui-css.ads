with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with Rose.UI.Documents;

package Rose.UI.Css is

   --  A stylesheet's rules, in the subset of CSS of ADR 0066, section 3
   --  (#1671). Rose.UI.Css_Parser reads them.

   ----------------
   -- Properties --
   ----------------

   --  Every property is a longhand. The parser expands margin, padding,
   --  border, border-width, border-style, border-color, border-top and the
   --  other sides, and gap, into these.

   type Property is
     (Width, Height, Min_Width, Min_Height, Max_Width, Max_Height,
      Margin_Top, Margin_Right, Margin_Bottom, Margin_Left,
      Padding_Top, Padding_Right, Padding_Bottom, Padding_Left,
      Border_Top_Width, Border_Right_Width, Border_Bottom_Width,
      Border_Left_Width,
      Border_Top_Style, Border_Right_Style, Border_Bottom_Style,
      Border_Left_Style,
      Border_Top_Color, Border_Right_Color, Border_Bottom_Color,
      Border_Left_Color,
      Display, Flex_Direction, Justify_Content, Align_Items, Align_Self,
      Flex_Grow, Flex_Shrink, Flex_Basis, Row_Gap, Column_Gap, Overflow,
      Color, Font_Family, Font_Size, Font_Weight, Font_Style, Text_Align,
      White_Space, Background_Color, Cursor, Visibility);

   function Property_Name (Item : Property) return String;
   --  The property's name in CSS: "margin-top" for Margin_Top.

   ------------
   -- Values --
   ------------

   type Hundredths is range -2 ** 31 + 1 .. 2 ** 31 - 1;
   --  A length, percentage or number, in hundredths: 150 is 1.5.

   type Colour_Channel is range 0 .. 255;

   type Colour is record
      Red, Green, Blue : Colour_Channel := 0;
      Alpha            : Colour_Channel := 255;
   end record;
   --  Alpha is 255 for every colour but transparent, whose is 0.

   Transparent : constant Colour := (0, 0, 0, 0);

   type Keyword is
     (Auto, None, Block, Flex, Row, Column,
      Flex_Start, Flex_End, Center, Space_Between, Space_Around,
      Space_Evenly, Stretch, Visible, Hidden, Solid,
      Normal, Bold, Italic, Left, Right, Pre, Monospace,
      Default, Text, Crosshair, Wait, Currentcolor);
   --  Currentcolor is a colour: the element's own color. A border that
   --  names no colour has it, as in CSS.

   function Keyword_Name (Item : Keyword) return String;
   --  The keyword in CSS: "space-between" for Space_Between.

   type Value_Kind is
     (Length_Value, Percentage_Value, Number_Value, Colour_Value,
      Keyword_Value);

   type Value (Kind : Value_Kind := Keyword_Value) is record
      case Kind is
         when Length_Value | Percentage_Value | Number_Value =>
            Amount : Hundredths;
            --  Pixels, a percentage, or a number.
         when Colour_Value =>
            Shade : Colour;
         when Keyword_Value =>
            Word : Keyword;
      end case;
   end record;

   function Image (Item : Value) return String;
   --  Item as CSS would write it: "12px", "50%", "1.5", "#rrggbb",
   --  "transparent", "auto".

   type Declaration is record
      Name  : Property;
      Item  : Value;
      Line  : Positive;
   end record;

   package Declaration_Vectors is
     new Ada.Containers.Vectors (Positive, Declaration);

   subtype Declaration_List is Declaration_Vectors.Vector;

   ---------------
   -- Selectors --
   ---------------

   type Pseudo_Class is (Hover, Focus, Active, Disabled, Checked);

   type Pseudo_Class_Set is array (Pseudo_Class) of Boolean;

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   type Combinator is (Descendant, Child);
   --  How a compound selector is related to the one before it.

   type Compound_Selector is record
      Any_Element : Boolean := True;
      Element     : Rose.UI.Documents.Element_Kind :=
        Rose.UI.Documents.Html_Element;
      Id          : Ada.Strings.Unbounded.Unbounded_String;
      Classes     : String_Vectors.Vector;
      Pseudo      : Pseudo_Class_Set := (others => False);
      Relation    : Combinator := Descendant;
   end record;
   --  "button.primary:hover": an element, unless Any_Element, with Id if
   --  it isn't empty, every class of Classes, and in each state of Pseudo.
   --  Relation says how it is related to the compound before it in the
   --  selector, if any.

   package Compound_Vectors is
     new Ada.Containers.Vectors (Positive, Compound_Selector);

   subtype Selector is Compound_Vectors.Vector;
   --  The compounds of a complex selector, from left to right: the last
   --  is the element that the selector matches.

   type Specificity is record
      Ids, Classes, Elements : Natural := 0;
   end record;
   --  As in CSS: the ids, the classes and pseudo-classes, and the element
   --  names, compared in that order.

   function "<" (Left, Right : Specificity) return Boolean;

   function Specificity_Of (Item : Selector) return Specificity;

   function Image (Item : Selector) return String;
   --  Item as CSS would write it: "nav > button.primary:hover".

   -----------
   -- Rules --
   -----------

   type Rule is record
      Match        : Selector;
      Weight       : Specificity;
      Declarations : Declaration_List;
      Line         : Positive;
   end record;
   --  One selector and its declarations. A rule with a list of selectors,
   --  "h1, h2 { ... }", is read as a rule for each, in order.

   package Rule_Vectors is new Ada.Containers.Vectors (Positive, Rule);

   subtype Stylesheet is Rule_Vectors.Vector;
   --  The rules, in the order they are written.

end Rose.UI.Css;
