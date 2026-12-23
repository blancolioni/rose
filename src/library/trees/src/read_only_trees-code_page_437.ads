--  Read_Only_Trees.Code_Page_437: names in code page 437, as old zip
--  archives (Appnote, appendix D) and FAT's short names and volume labels
--  store them, converted to UTF-8 for a tree. Nothing here is Rose's.

package Read_Only_Trees.Code_Page_437 is

   function To_UTF_8 (Text : String) return String;
   --  Text, read as code page 437, in UTF-8. Bytes below 128 are ASCII,
   --  as zip and FAT take them, not the code page's graphics; the bytes
   --  from 128 to 255 are the code page's, of one to three bytes each.

end Read_Only_Trees.Code_Page_437;
