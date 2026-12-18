with System.Storage_Elements;

with Rose.Drawing.Text.Font;

package body Rose.Drawing.Text is

   type Cell_Row is array (0 .. Cell_Width - 1) of Pixel;
   --  The pixels of one row of a cell

   Replacement : constant Font.Glyph :=
     (16#00#, 16#00#, 16#7E#, 16#42#, 16#42#, 16#42#, 16#42#, 16#42#,
      16#42#, 16#42#, 16#42#, 16#7E#, 16#00#, 16#00#, 16#00#, 16#00#);
   --  An empty box, for a character the font has no glyph for (#742).
   --  scripts/fb-text.py reads it from here.

   procedure Draw_Glyph
     (Target     : Bitmap;
      Column     : Natural;
      Row        : Natural;
      Glyph      : Font.Glyph;
      Foreground : Pixel;
      Background : Pixel);
   --  Draw Glyph in its cell.

   --------------------
   -- Draw_Character --
   --------------------

   procedure Draw_Character
     (Target     : Bitmap;
      Column     : Natural;
      Row        : Natural;
      Item       : Character;
      Foreground : Pixel;
      Background : Pixel)
   is
   begin
      Draw_Glyph (Target, Column, Row, Font.Glyphs (Item),
                  Foreground, Background);
   end Draw_Character;

   ---------------------
   -- Draw_Code_Point --
   ---------------------

   procedure Draw_Code_Point
     (Target     : Bitmap;
      Column     : Natural;
      Row        : Natural;
      Code       : Natural;
      Foreground : Pixel;
      Background : Pixel)
   is
   begin
      if Code <= Character'Pos (Character'Last) then
         Draw_Character (Target, Column, Row, Character'Val (Code),
                         Foreground, Background);
         return;
      end if;

      --  Font.Extra_Glyphs is in order of code point.

      declare
         Low  : Positive := Font.Extra_Glyphs'First;
         High : Natural := Font.Extra_Glyphs'Last;
      begin
         while Low <= High loop
            declare
               Middle : constant Positive := (Low + High) / 2;
               Item   : Font.Extra_Glyph renames
                          Font.Extra_Glyphs (Middle);
            begin
               if Item.Code = Code then
                  Draw_Glyph (Target, Column, Row, Item.Shape,
                              Foreground, Background);
                  return;
               elsif Item.Code < Code then
                  Low := Middle + 1;
               else
                  High := Middle - 1;
               end if;
            end;
         end loop;
      end;

      Draw_Glyph (Target, Column, Row, Replacement,
                  Foreground, Background);
   end Draw_Code_Point;

   ----------------
   -- Draw_Glyph --
   ----------------

   procedure Draw_Glyph
     (Target     : Bitmap;
      Column     : Natural;
      Row        : Natural;
      Glyph      : Font.Glyph;
      Foreground : Pixel;
      Background : Pixel)
   is
      use type Font.Glyph_Row;
      Left  : constant Natural := Column * Cell_Width;
      Top   : constant Natural := Row * Cell_Height;
   begin
      if Left + Cell_Width <= Target.Width
        and then Top + Cell_Height <= Target.Height
      then

         --  The whole cell is in Target, so each of its rows is drawn
         --  straight from the row's address, without cutting each pixel
         --  to Target (#787).

         for Y in Glyph'Range loop
            declare
               use System.Storage_Elements;
               Line : Cell_Row
                 with Import,
                      Address =>
                        Target.Pixels
                        + Storage_Offset
                            ((Top + Y) * Target.Stride + Left) * 4;
               Bits : constant Font.Glyph_Row := Glyph (Y);
            begin
               for X in Line'Range loop
                  Line (X) :=
                    (if (Bits and 2 ** (Cell_Width - 1 - X)) /= 0
                     then Foreground else Background);
               end loop;
            end;
         end loop;

      else
         for Y in Glyph'Range loop
            for X in 0 .. Cell_Width - 1 loop
               Set (Target, Left + X, Top + Y,
                    (if (Glyph (Y) and 2 ** (Cell_Width - 1 - X)) /= 0
                     then Foreground else Background));
            end loop;
         end loop;
      end if;
   end Draw_Glyph;

   ---------------
   -- Scroll_Up --
   ---------------

   procedure Scroll_Up
     (Target     : Bitmap;
      Column     : Natural;
      Row        : Natural;
      Columns    : Natural;
      Rows       : Natural;
      Lines      : Positive;
      Background : Pixel)
   is
      Kept : constant Natural := (if Lines < Rows then Rows - Lines else 0);
   begin
      if Kept > 0 then
         Move (Target, Cell (Column, Row + Lines, Columns, Kept),
               Column * Cell_Width, Row * Cell_Height);
      end if;
      Fill (Target, Cell (Column, Row + Kept, Columns, Rows - Kept),
            Background);
   end Scroll_Up;

   -------------------
   -- Toggle_Cursor --
   -------------------

   procedure Toggle_Cursor
     (Target : Bitmap;
      Column : Natural;
      Row    : Natural)
   is
   begin
      Invert (Target,
              (Column * Cell_Width, (Row + 1) * Cell_Height - 2,
               Cell_Width, 2));
   end Toggle_Cursor;

end Rose.Drawing.Text;
