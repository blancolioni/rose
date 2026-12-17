with Rose.Drawing;
with Rose.UI.Boxes;

package Rose.UI.Pages.Painting is

   --  Drawing a page that has been laid out (ADR 0066, sections 3, 6 and
   --  7, #1674) into a bitmap the page's size, such as its surface's
   --  buffer, with Rose.Drawing.
   --
   --  The page's background is the root element's background-color, or
   --  the body's if the root's is transparent, or white. Then each node
   --  is drawn in document order, its children over it:
   --
   --  * an element's background-color over its border box, and its
   --    borders;
   --  * the parts of a control that CSS doesn't describe, in its content
   --    box, in its color: a text field's value (as a middle dot
   --    for each character of a password), or
   --    its placeholder in grey, and a caret at its end when it has the
   --    focus; a text area's text and caret; a check box's tick and a
   --    radio button's dot when checked; a drop-down's chosen option and
   --    its arrow; a progress bar's fill; an image's pixels, over what is
   --    behind them by their alpha; a canvas's pixels. An image or a
   --    canvas fills its content box, scaled to it;
   --  * text, in the one font (Rose.Drawing.Text.Font): bold as each
   --    glyph struck twice, a pixel apart, italic slanted three pixels
   --    over its height, and a character outside Latin-1 as a box;
   --  * the scroll bars of an element that scrolls, over its contents.
   --
   --  Everything is cut to the area being drawn, and to the padding box
   --  of each element around it that clips. An element with visibility:
   --  hidden draws nothing of its own, but its children may.

   procedure Draw
     (Item   : Page;
      Target : Rose.Drawing.Bitmap;
      Area   : Rose.UI.Boxes.Rectangle);
   --  Draw Area of the page into Target, whose size is the page's. Nothing
   --  is drawn if the page has no size.

   procedure Redraw
     (Item   : in out Page;
      Target : Rose.Drawing.Bitmap;
      Drawn  : out Rose.UI.Boxes.Rectangle_List);
   --  Draw the page's damage into Target, and take it (Take_Damage): Drawn
   --  is the rectangles drawn, for the surface's Damage.

end Rose.UI.Pages.Painting;
