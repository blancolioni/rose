with Interfaces;
with System.Storage_Elements;

private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;
private with Rose.Lists.Format;

package Rose.Lists.Schema is

   --  A list held whole, such as a record file's bytes (ADR 0047, sections
   --  4 and 5): its header's record, and that record's values in one
   --  record's encoding. Rose.Lists.Typed and Rose.Lists.Any read a list
   --  from a stream; this reads it in place, for the records command,
   --  which finds each record from the records' lengths.
   --
   --  A record's values are its fields that aren't records, numbered from
   --  1 in its field table's order. A field within a record field is named
   --  by its dotted path, such as "origin.x".

   use System.Storage_Elements;

   Header_Prefix : constant Storage_Count := 16;
   --  The bytes of a header before its field table.

   function Header_Length (Prefix : Storage_Array) return Storage_Count;
   --  The length of the header that starts with Prefix, the first
   --  Header_Prefix bytes of a list. Raises Format_Error if Prefix is
   --  shorter, or isn't the start of a list.

   function Record_Length (Prefix : Storage_Array) return Storage_Count;
   --  The length of the record whose encoding starts with Prefix, from
   --  its first four bytes. Raises Format_Error if Prefix is shorter, or
   --  the length is shorter than a record's header.

   type Schema is tagged private;
   --  The record of a list. The default is the record of an empty list,
   --  which has no values and whose type id is 0.

   function Read (Header : Storage_Array) return Schema;
   --  The record of a list whose header is Header, all of it. Raises
   --  Format_Error if it is malformed.

   function Type_Id (Item : Schema) return Interfaces.Unsigned_64;

   function Value_Count (Item : Schema) return Natural;

   function Value_Name
     (Item  : Schema;
      Value : Positive)
      return String
     with Pre => Value <= Item.Value_Count;
   --  The value's dotted path, in lower case.

   function Value_Kind
     (Item  : Schema;
      Value : Positive)
      return Field_Kind
     with Pre => Value <= Item.Value_Count,
          Post => Value_Kind'Result /= Record_Field;

   function Value_Unit
     (Item  : Schema;
      Value : Positive)
      return String
     with Pre => Value <= Item.Value_Count;
   --  The symbol of a number's unit (ADR 0049, section 5), or "" if it
   --  has none.

   function Value_Prefixes
     (Item  : Schema;
      Value : Positive)
      return Prefix_Kind
     with Pre => Value <= Item.Value_Count;
   --  How a number's unit is scaled for display: No_Prefixes if it has
   --  no unit.

   function Value_Epoch
     (Item  : Schema;
      Value : Positive)
      return String
     with Pre => Value <= Item.Value_Count;
   --  The epoch of a number that is a moment, in ISO 8601 UTC, as
   --  "1970-01-01T00:00:00Z", or "" if it isn't one.

   --  The getters each take a value of the record and Bytes, the encoding
   --  of one of its records. Each raises Constraint_Error for a value of
   --  another kind, and Format_Error if the record is cut short or
   --  doesn't have the value, as one from a program built before the
   --  record gained it doesn't.

   function Get_Unsigned
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Interfaces.Unsigned_64
     with Pre => Value <= Item.Value_Count;

   function Get_Signed
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Interfaces.Integer_64
     with Pre => Value <= Item.Value_Count;

   function Get_Boolean
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Boolean
     with Pre => Value <= Item.Value_Count;

   function Get_Enumeration
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return String
     with Pre => Value <= Item.Value_Count;
   --  The literal, in lower case, or its position in decimal if the
   --  table doesn't have it.

   function Get_String
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return String
     with Pre => Value <= Item.Value_Count;

private

   package Path_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.Lists.Format.Path, Rose.Lists.Format."=");

   package Name_Vectors is
     new Ada.Containers.Vectors
       (Positive, Ada.Strings.Unbounded.Unbounded_String,
        Ada.Strings.Unbounded."=");

   type Schema is tagged
      record
         Type_Id : Interfaces.Unsigned_64 := 0;
         Table   : Rose.Lists.Format.Table;
         Paths   : Path_Vectors.Vector;
         Names   : Name_Vectors.Vector;
         --  Each value's path through Table, and its dotted name.
      end record;

end Rose.Lists.Schema;
