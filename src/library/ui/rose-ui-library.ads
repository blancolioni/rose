package Rose.UI.Library is

   --  Where Rose.UI's own files are (ADR 0062, #1676): the directory of
   --  the package UI.Html, which a command that links Rose.UI binds with
   --  the library role UI.Html_Library. On Rose that is
   --  //library/ui-html; a host program, or a test, can name another,
   --  such as the source tree's share directory (ADR 0062, section 5).

   Default_Directory : constant String := "//library/ui-html";

   function Directory return String;
   --  The directory, Default_Directory until Set_Directory names another.

   procedure Set_Directory (Path : String);
   --  Find Rose.UI's files in Path from now on.

   function Default_Stylesheet return String;
   --  The path of the stylesheet below every page (ADR 0066, section 5):
   --  default.css in Directory.

end Rose.UI.Library;
