package Tests.Render is

   function Render_Test return Boolean;
   --  The render command (ADR 0049; #1217), with its standard output a
   --  file. A list of Core.Files.File_Info written to it comes out as
   --  one JSON line for each record with Canonical, and as a table
   --  otherwise, once its writer is released, with only the columns it
   --  is given, if any; bytes that aren't a list come out as they went
   --  in. Everything is in a bank of the test's own, which it destroys
   --  at the end.

end Tests.Render;
