with Ada.Containers.Vectors;

with Rose.UI.Boxes;
with Rose.UI.Documents;
with Rose.UI.Styles;

package Rose.UI.Layout is

   --  Lays a styled page out in a surface's size (ADR 0066, section 3,
   --  #1673), into a box for each node (Rose.UI.Boxes).
   --
   --  The box model is CSS's, with content-box sizes: width, height, their
   --  minimums and maximums, margins, borders and padding, percentages of
   --  the containing block's width (and of its height, for heights, when
   --  that is definite). The root element is the surface's height unless
   --  it has a height of its own. Margins don't collapse.
   --
   --  display: block stacks an element's children from the top, each as
   --  wide as the element. Text, <span>, <b>, <i>, <label> and <br> flow
   --  as lines, wrapped between words, or at each line break with
   --  white-space: pre; a run of them between blocks is a line box of its
   --  own, as CSS's anonymous blocks are. Controls are boxes in the lines,
   --  as inline-block makes them in CSS, sized by their contents unless
   --  they have a width. Margins, borders and padding of the inline
   --  elements are ignored. In a line, text and controls are centred on
   --  the line's height. display: flex on any element makes it a block
   --  that lays its children out as flex items.
   --
   --  display: flex is CSS's flex layout on one line, with no wrapping:
   --  flex-direction row or column, justify-content, align-items,
   --  align-self, flex-grow, flex-shrink, flex-basis, the gaps, and auto
   --  margins on the main axis. Text among the items is an item of its
   --  own. An item's minimum size is its min-width or min-height, or 0.
   --
   --  overflow: hidden and auto cut the contents to the padding box, and
   --  a list box (<select size="N">) does too. auto, and a list box, give
   --  a scroll bar when the contents are larger, and keep a scroll offset.
   --  Positions are before scrolling: Screen_Box moves a box by the scroll
   --  offsets around it.
   --
   --  The controls' own sizes: a text field is its size attribute in
   --  characters (20 if it hasn't one) by a line; a check box and a radio
   --  button 12 by 12; a text area 20 characters by two lines; a drop-down
   --  as wide as its widest option, and an arrow, by a line; a list box as
   --  wide as its widest option, and a scroll bar, by size lines; a
   --  progress bar 160 by a line; <img> its picture's size (Images), or
   --  0 by 0 if it has none; <canvas> its width and height attributes,
   --  or 300 and 150. A width or height in CSS scales them.
   --  Their contents are theirs to draw, and take no space, except a list
   --  box's options, which are a line each. A button is sized by its
   --  contents, which are laid out as any element's.

   type Image_Size is record
      Known  : Boolean := False;
      Width  : Natural := 0;
      Height : Natural := 0;
   end record;
   --  The size of an <img>'s picture, if it is Known.

   package Image_Size_Vectors is
     new Ada.Containers.Vectors (Positive, Image_Size);

   subtype Image_Size_List is Image_Size_Vectors.Vector;
   --  Indexed by Node_Id. It may be shorter than the page, or empty.

   procedure Lay_Out
     (Doc    : Rose.UI.Documents.Document;
      Styles : Rose.UI.Styles.Style_List;
      Images : Image_Size_List;
      Width  : Natural;
      Height : Natural;
      Boxes  : in out Rose.UI.Boxes.Box_List);
   --  Lay Doc out, with the computed style of each node in Styles, and
   --  the size of each <img>'s picture in Images, in Width by Height
   --  pixels. Boxes is replaced with a box for each node, except that
   --  each element keeps the scroll offsets it had in Boxes, cut to what
   --  its new contents allow.

   function Screen_Box
     (Doc   : Rose.UI.Documents.Document;
      Boxes : Rose.UI.Boxes.Box_List;
      Node  : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Rectangle;
   --  Where Node is on the surface: its border box, or the rectangle
   --  around its text, moved by the scroll offset of each element around
   --  it that clips it, and cut to what those elements show. Empty if
   --  Node isn't shown, or can't be seen.

   function Element_At
     (Doc    : Rose.UI.Documents.Document;
      Styles : Rose.UI.Styles.Style_List;
      Boxes  : Rose.UI.Boxes.Box_List;
      X, Y   : Integer)
      return Rose.UI.Documents.Node_Id;
   --  The element at X, Y on the surface, for the pointer: the innermost
   --  one whose border box, or text, is there and can be seen, and the
   --  last in document order where several overlap. An element with
   --  visibility: hidden isn't found, but its children may be. No_Node
   --  if there is none.

   procedure Scroll_Offset
     (Doc    : Rose.UI.Documents.Document;
      Boxes  : Rose.UI.Boxes.Box_List;
      Node   : Rose.UI.Documents.Node_Id;
      DX, DY : out Integer);
   --  How far the elements around Node that clip it have moved it by
   --  scrolling: its box is drawn at Border_Box moved by DX, DY.

   procedure Scroll_To
     (Boxes : in out Rose.UI.Boxes.Box_List;
      Node  : Rose.UI.Documents.Node_Id;
      X, Y  : Integer);
   --  Scroll the element Node, which clips, to X, Y, cut to the range
   --  that its contents allow.

end Rose.UI.Layout;
