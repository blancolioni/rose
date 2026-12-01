package Tests.Records is

   function Records_Test return Boolean;
   --  Record files (ADR 0047, sections 4 and 5). A directory given a
   --  table with the records kind creates a file of it, which the records
   --  command serves. A list of Core.Files.File_Info written to it is read
   --  back by row and field, by its rows' encodings, and as a list again;
   --  a version appends, sets and deletes rows, which the file has only
   --  once they are committed, and refuses a row that isn't one record. An
   --  empty record file has no record, and refuses a row, and one whose
   --  bytes aren't a list fails. Everything is in a bank of the test's
   --  own, which it destroys at the end.

end Tests.Records;
