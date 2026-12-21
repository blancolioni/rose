--  Names in a zip archive: UTF-8, which is checked, or code page 437,
--  which is converted to UTF-8 (Appnote, appendix D).

private package Zip_Trees.Encoding is

   function Valid_UTF_8 (Text : String) return Boolean;
   --  True if Text is well-formed UTF-8: no overlong forms, surrogates or
   --  code points past U+10FFFF

   function From_Code_Page_437 (Text : String) return String;
   --  Text, read as code page 437, in UTF-8. Bytes below 128 are ASCII,
   --  as zip writers and readers take them, not the code page's graphics.

end Zip_Trees.Encoding;
