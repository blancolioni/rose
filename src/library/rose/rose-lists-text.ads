with System.Storage_Elements;

private with Rose.Lists.Format;

package Rose.Lists.Text is

   --  The canonical text form of records (ADR 0049): one JSON object for
   --  each record, whose members are its fields, named as its field table
   --  names them and in the table's order. The writer gives one text for
   --  each record, and the parser reads any record from its field table.
   --  idle's generated Image and Value, and the shell's text adapter,
   --  all go through this package, so they agree. Single values are
   --  Rose.Lists.Values'.
   --
   --  Text is UTF-8, in a String. Image gives no line feed: a list
   --  rendered as text puts one after each element.

   use System.Storage_Elements;

   type Text_Table is private;
   --  A field table, parsed once for many records.

   function To_Table (Fields : Storage_Array) return Text_Table;
   --  The field table Fields, as a record's _Fields function returns it.
   --  Raises Format_Error if it is malformed.

   function Image
     (Table : Text_Table;
      Item  : Storage_Array)
      return String;
   --  The canonical text of the record whose encoding is Item. A string
   --  field's bytes that aren't valid UTF-8 are each written as U+FFFD.
   --  Raises Format_Error if Item is cut short.

   function Image
     (Fields : Storage_Array;
      Item   : Storage_Array)
      return String
   is (Image (To_Table (Fields), Item));

   function Value
     (Table    : Text_Table;
      Text     : String;
      Defaults : Storage_Array;
      Required : String)
      return Storage_Array;
   --  The encoding of the record that Text gives, one JSON object, which
   --  may have whitespace around it and between its tokens, and a line
   --  feed after it. Its members can be in any order. A member the table
   --  doesn't have is ignored. A missing field takes its value from
   --  Defaults, the encoding of a record of the same table holding its
   --  defaults, unless Required names it: Required is the dotted names of
   --  the fields that have no default, each followed by a space, as
   --  "label where.file ". An enumeration literal can be in any case.
   --
   --  Raises Format_Error, naming the field, for a missing field that is
   --  required, a duplicate member, a value of the wrong kind, a number
   --  out of its field's range or with a fraction or an exponent, an
   --  unknown enumeration literal, a string that isn't valid UTF-8, and
   --  anything after the object.

   function Value
     (Table : Text_Table;
      Text  : String)
      return Storage_Array;
   --  The same, for a reader with no defaults, such as a shell reading
   --  records it wasn't built with: every field is required.

   function Value
     (Fields   : Storage_Array;
      Text     : String;
      Defaults : Storage_Array;
      Required : String)
      return Storage_Array
   is (Value (To_Table (Fields), Text, Defaults, Required));

private

   type Text_Table is
      record
         Fields : Rose.Lists.Format.Table;
      end record;

end Rose.Lists.Text;
