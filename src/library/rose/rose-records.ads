package Rose.Records is

   --  Record files (ADR 0047, sections 4 and 5): files of the
   --  Records.Sequence kind, whose bytes are a list of one record (ADR
   --  0048, section 7), and which the records command serves by row.

   Type_Error : exception;
   --  A record file holds a list of another record than the one a program
   --  asked for.

end Rose.Records;
