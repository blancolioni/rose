package Rose.Lists is

   --  Lists of records (ADR 0048, section 7): a header, which is a format
   --  word, the record's type id and its field table (idle#145), and then
   --  the records' encodings (idle#114). A typed stream carries one.
   --
   --  Rose.Lists.Typed reads and writes a list of a record known when the
   --  program is built, and Rose.Lists.Any a list of any record, through
   --  its field table, for a command generic over its records (idle#142).
   --  Both read with a forward-only cursor.

   Format_Error : exception;
   --  The bytes aren't a list, or not of the record expected, or a record
   --  in it is cut short or doesn't decode.

   Default_Capacity : constant := 4096;
   --  The size of a cursor's or a writer's buffer, unless it is given.

   type Field_Kind is
     (Unsigned_Field, Signed_Field, Boolean_Field, Enumeration_Field,
      String_Field, Record_Field);

   type Prefix_Kind is (No_Prefixes, Decimal, Binary);
   --  How a number's unit is scaled for display, by the word that the
   --  field table gives: 0, 1 or 2 (ADR 0049, section 5).
   --  The kind of a field, from its list's field table.

end Rose.Lists;
