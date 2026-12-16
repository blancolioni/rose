with Ada.Containers.Vectors;

with Rose.UI.Css;                use Rose.UI.Css;

package Rose.UI.Styles is

   --  An element's computed style (ADR 0066, section 3, #1672): a value
   --  for every property of the subset, after the cascade, inheritance and
   --  the initial values. Lengths are whole pixels; percentages, auto and
   --  none are kept for layout to resolve. Colours are RGBA, with
   --  currentcolor resolved to the element's color.

   type Side is (Top, Right, Bottom, Left);

   type Length_Kind is (Pixels, Percentage, Auto, None);

   type Length (Kind : Length_Kind := Pixels) is record
      case Kind is
         when Pixels =>
            Size : Integer;
         when Percentage =>
            Percent : Hundredths;
         when Auto | None =>
            null;
      end case;
   end record;

   Zero        : constant Length := (Pixels, 0);
   Auto_Length : constant Length := (Kind => Auto);
   No_Length   : constant Length := (Kind => None);

   function Image (Item : Length) return String;
   --  "12px", "50%", "auto" or "none".

   function To_Pixels (Amount : Hundredths) return Integer;
   --  Amount, in hundredths of a pixel, rounded to the nearest pixel,
   --  halves away from zero.

   subtype Display_Value is Keyword
     with Static_Predicate => Display_Value in Block | Flex | None;
   subtype Direction_Value is Keyword
     with Static_Predicate => Direction_Value in Row | Column;
   subtype Justify_Value is Keyword
     with Static_Predicate => Justify_Value in
       Flex_Start | Flex_End | Center | Space_Between | Space_Around
         | Space_Evenly;
   subtype Align_Value is Keyword
     with Static_Predicate => Align_Value in
       Auto | Flex_Start | Flex_End | Center | Stretch;
   subtype Overflow_Value is Keyword
     with Static_Predicate => Overflow_Value in Visible | Hidden | Auto;
   subtype Border_Style_Value is Keyword
     with Static_Predicate => Border_Style_Value in Solid | None;
   subtype Weight_Value is Keyword
     with Static_Predicate => Weight_Value in Normal | Bold;
   subtype Font_Style_Value is Keyword
     with Static_Predicate => Font_Style_Value in Normal | Italic;
   subtype Text_Align_Value is Keyword
     with Static_Predicate => Text_Align_Value in Left | Right | Center;
   subtype White_Space_Value is Keyword
     with Static_Predicate => White_Space_Value in Normal | Pre;
   subtype Cursor_Value is Keyword
     with Static_Predicate => Cursor_Value in
       Default | Text | Crosshair | Wait;
   subtype Visibility_Value is Keyword
     with Static_Predicate => Visibility_Value in Visible | Hidden;

   type Side_Lengths is array (Side) of Length;
   type Side_Widths is array (Side) of Natural;
   type Side_Styles is array (Side) of Border_Style_Value;
   type Side_Colours is array (Side) of Colour;

   Black : constant Colour := (0, 0, 0, 255);

   type Computed_Style is record
      Width            : Length := Auto_Length;
      Height           : Length := Auto_Length;
      Min_Width        : Length := Auto_Length;
      Min_Height       : Length := Auto_Length;
      Max_Width        : Length := No_Length;
      Max_Height       : Length := No_Length;
      Margin           : Side_Lengths := (others => Zero);
      Padding          : Side_Lengths := (others => Zero);
      Border_Width     : Side_Widths := (others => 0);
      Border_Style     : Side_Styles := (others => None);
      Border_Color     : Side_Colours := (others => Black);
      Display          : Display_Value := Block;
      Flex_Direction   : Direction_Value := Row;
      Justify_Content  : Justify_Value := Flex_Start;
      Align_Items      : Align_Value := Stretch;
      Align_Self       : Align_Value := Auto;
      Flex_Grow        : Hundredths := 0;
      Flex_Shrink      : Hundredths := 100;
      Flex_Basis       : Length := Auto_Length;
      Row_Gap          : Length := Zero;
      Column_Gap       : Length := Zero;
      Overflow         : Overflow_Value := Visible;
      Color            : Colour := Black;
      Background_Color : Colour := Transparent;
      Font_Weight      : Weight_Value := Normal;
      Font_Style       : Font_Style_Value := Normal;
      Text_Align       : Text_Align_Value := Left;
      White_Space      : White_Space_Value := Normal;
      Cursor           : Cursor_Value := Default;
      Visibility       : Visibility_Value := Visible;
   end record;
   --  The defaults are CSS's initial values, except that a border's
   --  width is 0 until it has a style, as CSS computes it, and the cursor
   --  is default, since the subset hasn't auto.

   Initial : constant Computed_Style := (others => <>);

   function Inherit (Parent : Computed_Style) return Computed_Style;
   --  The initial style, with the inherited properties of Parent: color,
   --  font-weight, font-style, text-align, white-space, cursor and
   --  visibility. A text node's style is its element's, inherited so.

   package Style_Vectors is
     new Ada.Containers.Vectors (Positive, Computed_Style);

   subtype Style_List is Style_Vectors.Vector;
   --  A style for each node of a page, indexed by Node_Id.

end Rose.UI.Styles;
