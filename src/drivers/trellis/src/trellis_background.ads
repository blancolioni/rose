with Interfaces;

package Trellis_Background is

   --  Where trellis draws a background image on its root (ADR 0051,
   --  section 2), with no I/O, so that it is tested on the host. The image
   --  comes a row at a time, from the top, as Rose.Images.QOI decodes it:
   --  for each image row, Iterate_Rows gives the root rows that show it,
   --  and Source_Column gives, for each root column, the image column it
   --  shows.

   type Placement is (Centre, Tile, Fill);
   --  Centre: in the middle of the root at the image's own size, its
   --  edges cut off if it is larger. Tile: repeated from the top left
   --  corner. Fill: scaled to cover the root, keeping its shape, with
   --  what overhangs cut off evenly on both sides.

   type Image_Fit is private;

   function Fit
     (Root_Width, Root_Height   : Positive;
      Image_Width, Image_Height : Positive;
      Place                     : Placement)
      return Image_Fit;

   No_Column : constant Integer := -1;

   function Source_Column
     (Item : Image_Fit;
      X    : Natural)
      return Integer
     with Post => Source_Column'Result >= No_Column;
   --  The image column that root column X shows, or No_Column if X shows
   --  none of the image.

   generic
      with procedure Process (Root_Row : Natural);
   procedure Iterate_Rows
     (Item      : Image_Fit;
      Image_Row : Natural);
   --  Call Process for each root row that shows Image_Row, from the top.
   --  Scaled down to fill, an image row may show on none.

   subtype Pixel is Interfaces.Unsigned_32;
   --  Alpha or nothing, red, green and blue, from the top byte down.

   function Blend
     (Over  : Pixel;
      Under : Pixel)
      return Pixel;
   --  Over, whose top byte is its alpha, drawn on Under: each of red,
   --  green and blue is (A * Over + (255 - A) * Under + 127) / 255. The
   --  top byte of the result is 0, as a surface's pixels have it.

private

   type Image_Fit is
      record
         Root_Width, Root_Height   : Positive := 1;
         Image_Width, Image_Height : Positive := 1;
         Place                     : Placement := Centre;
         Left, Top                 : Integer := 0;
         --  Centre: where the image's top left corner is on the root.
         --  Fill: how much of the scaled image is cut off on the left and
         --  at the top.
         Scale_Up, Scale_Down      : Positive := 1;
         --  Fill: the image is scaled by Scale_Up / Scale_Down.
      end record;

end Trellis_Background;
