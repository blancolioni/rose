with System.Storage_Elements;

with Rose.Objects;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;

private with Rose.Lists.Format;

generic
   type Element_Type is private;
   Type_Id : Rose.Objects.Endpoint_Id;
   with function Fields return System.Storage_Elements.Storage_Array;
   with function Encoded_Length
     (Item : Element_Type)
      return System.Storage_Elements.Storage_Count;
   with procedure Encode
     (Item   : Element_Type;
      Buffer : in out System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset);
   with procedure Decode
     (Buffer : System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset;
      Item   : out Element_Type);
package Rose.Lists.Typed is

   --  A list of a record that the program was built with (ADR 0048,
   --  section 7; #140): the record's type, its type id, its field table
   --  and its codec, as idle generates them in the record's package. A
   --  command's stream of a record is an instance (Rose #1216, idle#142).
   --
   --  A list from a program built with an older or newer record still
   --  reads: the codec gives a field it doesn't have its default, and
   --  skips one it doesn't know (idle#114).

   Default_Capacity : constant := Rose.Lists.Default_Capacity;

   ------------
   -- Cursor --
   ------------

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  A forward-only position in a list read from Source: on a record, or
   --  past the last. A record longer than Capacity is read whole.

   procedure Start (Position : in out Cursor);
   --  Read the list's header, and move to its first record. A command's
   --  main does this before it calls the command. An empty stream is an
   --  empty list. Raises Format_Error if Source isn't a list of
   --  Element_Type. Does nothing once the cursor has started.

   function Has_Element (Position : Cursor) return Boolean;
   --  False once the list has ended.

   procedure Next (Position : in out Cursor);
   --  Move to the next record. There is no going back.

   function Element (Position : Cursor) return Element_Type
     with Pre => Has_Element (Position);
   --  The current record, decoded.

   ------------
   -- Writer --
   ------------

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  A list written to Target: the header, sent with the first record or
   --  by Flush, and whole records, kept until Capacity is full. A record
   --  longer than Capacity is sent by itself.

   procedure Put
     (Item  : in out Writer;
      Value : Element_Type);

   procedure Flush (Item : in out Writer);
   --  Send what Item holds, with the header if nothing has been sent, so
   --  that a list with no records is still a list. A command's main does
   --  this when the command returns.

   --  Put and Flush raise Rose.Command_Line.Command_Failed, with a
   --  message, if Target refuses what they send (#2114).

private

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Data : Rose.Lists.Format.Input (Source, Capacity);
      end record;

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Data    : Rose.Lists.Format.Output (Target, Capacity);
         Started : Boolean := False;
      end record;

end Rose.Lists.Typed;
