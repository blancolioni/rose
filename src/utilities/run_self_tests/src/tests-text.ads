package Tests.Text is

   function Lines_Test return Boolean;
   --  Launch a file server, write text to it, and read it back as lines
   --  (ADR 0047, section 6): through the file's own cap, and through its
   --  File_Cap, which is a Text.Lines cap that a File client can use too.
   --  Line endings are a line feed or a carriage return and a line feed,
   --  a last line needs neither, and an empty file has no lines.

   function Line_Edit_Test return Boolean;
   --  Replace, insert and delete lines in a version of a file, which
   --  change the file only when the version is committed. A line with a
   --  line feed in it, and a line that isn't there, are refused.

end Tests.Text;
