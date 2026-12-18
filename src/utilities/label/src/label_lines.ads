package Label_Lines is

   --  What label shows of a line it reads (#1719). It needs nothing from
   --  Rose, so its tests run on the host.

   pragma Pure;

   function Shown
     (Line    : String;
      Columns : Natural)
      return String;
   --  Line as label draws it, in at most Columns characters, each one a
   --  Latin-1 character that the font has a glyph for. Line is UTF-8,
   --  without its line feed. A carriage return at its end is dropped, as
   --  a line from a CRLF file has one. Other control characters become
   --  spaces, a character outside Latin-1 becomes '?', and so does a
   --  byte that isn't part of a UTF-8 sequence. What doesn't fit in
   --  Columns is cut off at the end.

end Label_Lines;
