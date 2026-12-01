package Tests.Direct is

   function Direct_Test return Boolean;
   --  Rose.Records.Direct over a record file of Core.Files.File_Info
   --  (ADR 0047, section 5; #1157). An empty record file opens with no
   --  rows, and a version of it is given the list's header. A version
   --  appends, replaces and deletes rows, which the file has only once
   --  they are committed, and a rollback drops them; rows read back as
   --  they were written, a row longer than a first read among them. A
   --  program built with another record can open neither the file nor a
   --  version of it, and bytes that aren't a list don't open. Everything
   --  is in a bank of the test's own, which it destroys at the end.

end Tests.Direct;
