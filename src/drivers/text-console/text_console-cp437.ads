with Rose.UTF_8;

package Text_Console.CP437 with Pure is

   --  The characters of the VGA text page: code page 437, the IBM PC's
   --  (#742). vga-console draws a code point as the byte of the glyph
   --  that shows it, and reads the boot console's bytes back as code
   --  points.

   type Byte is range 0 .. 255;

   Replacement : constant Byte := 16#FE#;
   --  The glyph drawn for a code point that the page has no glyph for:
   --  a black square, U+25A0. Code page 437 has no replacement character
   --  or box of its own.

   function To_Byte (Code : Rose.UTF_8.Code_Point) return Byte;
   --  The byte whose glyph shows Code. Below 16#80# a code point is its
   --  own byte. Above it, the code point is looked for among the 128
   --  glyphs of the page's upper half, and is Replacement if it isn't
   --  there.

   function To_Code_Point (Item : Byte) return Rose.UTF_8.Code_Point;
   --  The code point that the glyph of Item shows. Below 16#80# a byte
   --  is its own code point.

end Text_Console.CP437;
