with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with Interfaces;
with System.Storage_Elements;

with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;

private package Rose.Lists.Format is

   --  What Rose.Lists.Typed and Rose.Lists.Any share: the bytes of a
   --  list's header, reading whole records from a stream and writing them
   --  to one, and a record's fields, found through its field table.

   use System.Storage_Elements;

   package Unsigned renames Standard.Interfaces;
   use type Unsigned.Unsigned_32;

   Format_Word   : constant Unsigned.Unsigned_32 := 16#3253_4C52#;
   --  "RLS2" in its bytes, little-endian: the field table gives each
   --  number's unit, prefixes and epoch (idle#118, ADR 0049). No release
   --  wrote "RLS1", whose table had only the unit, which was empty.

   Header_Length : constant Storage_Count := 16;
   --  The format word, the type id and the table's length.

   function Get_Word
     (Buffer : Storage_Array;
      Index  : Storage_Offset)
      return Unsigned.Unsigned_32;
   --  The little-endian word at Buffer (Index .. Index + 3).

   procedure Put_Word
     (Buffer : in out Storage_Array;
      Last   : in out Storage_Offset;
      Value  : Unsigned.Unsigned_32);
   --  Value at Buffer (Last + 1 .. Last + 4), and Last after it.

   function Padded (Length : Storage_Count) return Storage_Count
   is ((Length + 3) / 4 * 4);
   --  Length, up to a multiple of four, as a string's bytes are sent.

   function Record_Length
     (Buffer : Storage_Array;
      Index  : Storage_Offset)
      return Storage_Count
   is (Storage_Count (Get_Word (Buffer, Index) and 16#FF_FFFF#));
   --  The length of the record whose encoding starts at Index.

   function Record_Count
     (Buffer : Storage_Array;
      Index  : Storage_Offset)
      return Natural
   is (Natural (Unsigned.Shift_Right (Get_Word (Buffer, Index), 24)));
   --  The number of fields that its sender gave it.

   function Header
     (Type_Id : Unsigned.Unsigned_64;
      Table   : Storage_Array)
      return Storage_Array;
   --  The header of a list of the record Type_Id, whose field table is
   --  Table.

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Storage_Element);

   function To_Array (Item : Byte_Vectors.Vector) return Storage_Array;
   function To_Vector (Item : Storage_Array) return Byte_Vectors.Vector;

   -----------
   -- Input --
   -----------

   type Input
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : Storage_Count)
   is limited
      record
         Buffer     : Storage_Array (1 .. Capacity);
         First      : Storage_Offset := 1;
         Last       : Storage_Offset := 0;
         Ended      : Boolean := False;
         --  Source has no more.
         Started    : Boolean := False;
         Has_Header : Boolean := False;
         --  False for an empty stream, which is an empty list.
         Type_Id    : Unsigned.Unsigned_64 := 0;
         Table      : Byte_Vectors.Vector;
         --  The header's field table, if Start kept it.
         Present    : Boolean := False;
         --  There is a current record.
         Length     : Storage_Count := 0;
         --  The current record's length.
         Long       : Boolean := False;
         --  The current record is longer than Buffer, so it is in Whole.
         Whole      : Byte_Vectors.Vector;
      end record;
   --  Whole records read from Source. The current record is at
   --  Buffer (First .. First + Length - 1), or in Whole if it is Long.

   procedure Start
     (Item       : in out Input;
      Keep_Table : Boolean);
   --  Read the header, keeping its field table if Keep_Table, and move to
   --  the first record. An empty stream is an empty list. Raises
   --  Format_Error if Source isn't a list. Does nothing if Item has
   --  started.

   procedure Next (Item : in out Input);
   --  Move past the current record to the next, if there is one. Raises
   --  Format_Error for a record cut short.

   function Current (Item : Input) return Storage_Array;
   --  The current record's encoding.

   ------------
   -- Output --
   ------------

   type Output
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : Storage_Count)
   is limited
      record
         Buffer : Storage_Array (1 .. Capacity);
         Last   : Storage_Offset := 0;
      end record;

   procedure Write
     (Item : in out Output;
      Data : Storage_Array);
   --  Data, a header or a whole record, to Target: kept in Buffer with
   --  what is there, after sending that if Data doesn't fit, or sent by
   --  itself if it is longer than Buffer. A record is never split
   --  between two writes.

   procedure Flush (Item : in out Output);
   --  Send what Buffer holds.

   ------------
   -- Tables --
   ------------

   type Prefix_Kind is (No_Prefixes, Decimal, Binary);
   --  How a number's unit is scaled for display, by the word that the
   --  field table gives: 0, 1 or 2 (ADR 0049, section 5).

   type Wire_Kind is range 1 .. 8;
   --  A field's kind in its field table (idle#145): an unsigned word or
   --  double word, a signed word or double word, a Boolean, an
   --  enumeration, a string or a record.

   function Kind_Of (Wire : Wire_Kind) return Field_Kind
   is (case Wire is
          when 1 | 2 => Unsigned_Field,
          when 3 | 4 => Signed_Field,
          when 5     => Boolean_Field,
          when 6     => Enumeration_Field,
          when 7     => String_Field,
          when 8     => Record_Field);

   type Field_Description is
      record
         Name          : Ada.Strings.Unbounded.Unbounded_String;
         Wire          : Wire_Kind := 1;
         First_Literal : Positive := 1;
         Literal_Count : Natural := 0;
         --  An enumeration's literals, in Table.Literals.
         First_Child   : Positive := 1;
         Child_Count   : Natural := 0;
         --  A record's fields, in Table.Fields.
         Unit          : Ada.Strings.Unbounded.Unbounded_String;
         Prefixes      : Prefix_Kind := No_Prefixes;
         Epoch         : Ada.Strings.Unbounded.Unbounded_String;
         --  A number's unit, as ADR 0049 (section 5) gives it: "" and
         --  No_Prefixes if it has none, and its epoch, "" if it isn't
         --  a moment.
      end record;

   package Field_Vectors is
     new Ada.Containers.Vectors (Positive, Field_Description);

   package Name_Vectors is
     new Ada.Containers.Vectors
       (Positive, Ada.Strings.Unbounded.Unbounded_String,
        Ada.Strings.Unbounded."=");

   type Table is
      record
         Fields    : Field_Vectors.Vector;
         Literals  : Name_Vectors.Vector;
         Top_Count : Natural := 0;
         --  The record's own fields are Fields (1 .. Top_Count); a
         --  record field's are after them.
      end record;

   function Parse_Table (Bytes : Storage_Array) return Table;
   --  The field table Bytes. Raises Format_Error if it is malformed.

   Max_Depth : constant := 8;

   type Index_Array is array (1 .. Max_Depth) of Natural;

   type Path is
      record
         Depth   : Natural := 0;
         Indices : Index_Array := (others => 0);
         --  The field at each depth, by its index in Table.Fields.
      end record;
   --  A field of a record, or of a record in it.

   function Key (Name : String) return String;
   --  Name in lower case, with "-" as "_", as a field table names fields.

   function Find
     (Item   : Table;
      Name   : String;
      Result : out Path)
      return Boolean;
   --  The field Name, a field's name or a dotted path through records,
   --  without regard to case, and with "-" the same as "_".

   function Wire_Of
     (Item  : Table;
      Field : Path)
      return Wire_Kind
   is (Item.Fields (Field.Indices (Field.Depth)).Wire);

   procedure Locate
     (Item   : Table;
      Field  : Path;
      Bytes  : Storage_Array;
      First  : out Storage_Offset;
      Last   : out Storage_Offset);
   --  The bytes of Field in Bytes, the encoding of a record whose field
   --  table is Item. Raises Format_Error if the record doesn't have it.

   function Field_Bytes
     (Item  : Table;
      Field : Path;
      Bytes : Storage_Array)
      return Storage_Array;
   --  The same, as an array.

   function Join_Record
     (Count  : Natural;
      Fields : Storage_Array)
      return Storage_Array;
   --  The encoding of a record of Count fields whose encodings are
   --  Fields, in order: its header word, then Fields.

end Rose.Lists.Format;
