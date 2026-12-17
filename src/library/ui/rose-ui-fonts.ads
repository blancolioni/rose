package Rose.UI.Fonts is

   --  How big text is (ADR 0066, section 7, #1673). There is one font,
   --  Spleen, whose glyphs are 8 by 16 pixels, and every line is the
   --  height of one glyph. Layout asks here, and never multiplies by 8
   --  itself, so that a proportional font changes only this package.

   function Line_Height return Positive
   is (16);
   --  The height of a line of text, in pixels.

   function Average_Width return Positive
   is (8);
   --  The width of a typical character, for a control whose size is
   --  given in characters, such as <input size="20">.

   function Width (Text : String) return Natural;
   --  The width of Text, which is UTF-8, in pixels. Each character is a
   --  glyph, those outside Latin-1 included, which are drawn as a box.

end Rose.UI.Fonts;
