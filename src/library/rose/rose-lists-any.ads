with System.Storage_Elements;

with Rose.Command_Line;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;

private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;
private with Interfaces;
private with Rose.Lists.Format;

package Rose.Lists.Any is

   --  A list of any record, read through the field table in its header,
   --  for a command that is generic over its records (idle#142, ADR
   --  0048, sections 3 and 5): "command Rose.Core.Sort (T)" is passed a
   --  Cursor for its input and a Writer for its output, and its main
   --  starts the writer with the cursor's header, so that the record
   --  passes through.

   Default_Capacity : constant := Rose.Lists.Default_Capacity;

   Unknown_Field : exception renames Rose.Command_Line.Command_Failed;
   --  Find of a name that the list's record doesn't have. A command's
   --  main finds a field of T before it calls the command, so a name
   --  that isn't there fails the command, which says why.

   ------------
   -- Cursor --
   ------------

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  A forward-only position in a list read from Source: on a record, or
   --  past the last. The current record stays in the cursor's buffer
   --  until Next, so its fields are read in place. A record longer than
   --  Capacity is read whole.

   procedure Start (Position : in out Cursor);
   --  Read the list's header, and move to its first record. A command's
   --  main does this before it calls the command. An empty stream is an
   --  empty list. Raises Format_Error if Source isn't a list. Does
   --  nothing once the cursor has started.

   function Has_Element (Position : Cursor) return Boolean;
   --  False once the list has ended. An empty list never has one.

   procedure Next (Position : in out Cursor);
   --  Move to the next record. There is no going back.

   ------------------
   -- Element_Type --
   ------------------

   type Element_Type is private;
   --  A copy of one record, which a command can keep, in a container of
   --  its own.

   function Element (Position : Cursor) return Element_Type
     with Pre => Has_Element (Position);

   -----------
   -- Field --
   -----------

   type Field is private;
   --  A field of a list's record, found in its header. It is for that
   --  list's records, and the copies of them; for any other, Get raises
   --  Constraint_Error.

   function Find
     (Position : Cursor;
      Name     : String)
      return Field;
   --  The field Name, a name or a dotted path through records, without
   --  regard to case and with "-" the same as "_". Raises Unknown_Field
   --  if the record has no such field. An empty list has no record, so
   --  any name is found, and nothing is ever read through it.

   function Name (Item : Field) return String;
   function Kind (Item : Field) return Field_Kind;

   -----------
   -- Value --
   -----------

   type Value is private;
   --  One field of one record.

   function Get
     (Position : Cursor;
      Of_Field : Field)
      return Value
     with Pre => Has_Element (Position);

   function Get
     (Item     : Element_Type;
      Of_Field : Field)
      return Value;
   --  Both raise Constraint_Error for a field that is a record.

   overriding function "=" (Left, Right : Value) return Boolean;
   function "<" (Left, Right : Value) return Boolean;
   --  Numbers by value, strings by code point, enumerations by position,
   --  and False before True. Values of different kinds raise
   --  Constraint_Error.

   function Image (Item : Value) return String;
   --  A number in decimal, a Boolean as True or False, an enumeration's
   --  literal, or a string as it is.

   function To_Natural (Item : Value) return Natural;
   function To_String (Item : Value) return String;
   function To_Boolean (Item : Value) return Boolean;
   --  Each raises Constraint_Error for a field of another kind, or a
   --  number out of range.

   ------------
   -- Writer --
   ------------

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  A list written to Target, of the record of the cursor it is started
   --  like: the header, and whole records, kept until Capacity is full.

   procedure Start
     (Item : in out Writer;
      Like : Cursor'Class);
   --  Write the header of Like's list, so that the record passes
   --  through. A command's main does this before it calls the command.
   --  If Like's list is an empty stream, Item writes nothing at all.

   procedure Put
     (Item : in out Writer;
      From : Cursor'Class)
     with Pre => From.Has_Element;
   --  Copy the record at From, without decoding it.

   procedure Put
     (Item  : in out Writer;
      Value : Element_Type);
   --  Write a copy kept from a cursor.

   --  Both raise Constraint_Error for a record of another list's record,
   --  or if Item hasn't started.

   procedure Flush (Item : in out Writer);
   --  Send what Item holds. A command's main does this when the command
   --  returns.

   --  Start, Put and Flush raise Command_Failed, with a message, if
   --  Target refuses what they send (#2114).

private

   package Unsigned renames Standard.Interfaces;

   type View_Entry is
      record
         Target    : Positive := 1;
         --  The field of the bound, by its position.
         Is_Source : Boolean := False;
         Source    : Rose.Lists.Format.Path;
         --  A field of the source; otherwise a constant.
         Bytes     : Rose.Lists.Format.Byte_Vectors.Vector;
         --  The constant's encoding.
      end record;

   package View_Vectors is
     new Ada.Containers.Vectors (Positive, View_Entry);

   type View_Data is
      record
         Table    : Rose.Lists.Format.Table;
         --  The bound's field table.
         Default  : Rose.Lists.Format.Byte_Vectors.Vector;
         --  The encoding of a bound record whose fields are defaults.
         Entries  : View_Vectors.Vector;
      end record;
   --  A bound's view (Rose.Lists.Any.Views), resolved against the list's
   --  header.

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Data  : Rose.Lists.Format.Input (Source, Capacity);
         Table : Rose.Lists.Format.Table;
         View  : View_Data;
      end record;

   type Element_Type is
      record
         Type_Id : Unsigned.Unsigned_64 := 0;
         Bytes   : Rose.Lists.Format.Byte_Vectors.Vector;
      end record;

   type Field is
      record
         Valid   : Boolean := False;
         --  False for a field of an empty list.
         Type_Id : Unsigned.Unsigned_64 := 0;
         Table   : Rose.Lists.Format.Table;
         Path    : Rose.Lists.Format.Path;
      end record;

   type Value is
      record
         Kind     : Field_Kind := Unsigned_Field;
         Number   : Unsigned.Unsigned_64 := 0;
         --  An unsigned number, a signed one as its bits, a Boolean as 0
         --  or 1, or an enumeration's position.
         Text     : Ada.Strings.Unbounded.Unbounded_String;
         --  A string, or an enumeration's literal.
      end record;

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Data       : Rose.Lists.Format.Output (Target, Capacity);
         Started    : Boolean := False;
         Has_Header : Boolean := False;
         Type_Id    : Unsigned.Unsigned_64 := 0;
      end record;

end Rose.Lists.Any;
