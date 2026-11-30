package Tests.Kinds is

   function Kind_Test return Boolean;
   --  Kinds of file in directories (ADR 0047, section 1). A directory
   --  given a table with the test kind creates a file of it, which its
   --  own process serves, and says so through Entry_Kind, to a reader too;
   --  an ordinary file's kind is Text.Lines's. An unknown kind makes no
   --  entry, a directory's subdirectories have its kinds, and a directory
   --  without a table makes only ordinary files. Everything is in a bank
   --  of the test's own, which it destroys at the end.

end Tests.Kinds;
