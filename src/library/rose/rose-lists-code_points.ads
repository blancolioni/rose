with System.Storage_Elements;

with Rose.Code_Points;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;

private with Rose.UTF_8;

package Rose.Lists.Code_Points is

   --  A list of Code_Point: text (ADR 0013, section 3; #1724). It has no
   --  header (ADR 0048, section 5), and its code points are packed as
   --  UTF-8, so its bytes are the same as a byte stream of UTF-8 text,
   --  which the consoles serve (ADR 0048, section 7). A command's stream
   --  of Code_Point is this package, which idle renames (idle#177), with
   --  the same Cursor and Writer as Rose.Lists.Typed.

   subtype Code_Point is Rose.Code_Points.Code_Point;

   Default_Capacity : constant := Rose.Lists.Default_Capacity;

   ------------
   -- Cursor --
   ------------

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  A forward-only position in the text read from Source: on a code
   --  point, or past the last. A code point split between two reads is
   --  joined.

   procedure Start (Position : in out Cursor);
   --  Move to the first code point. A command's main does this before it
   --  calls the command. An empty stream is empty text. Raises
   --  Format_Error if Source's bytes aren't UTF-8. Does nothing once the
   --  cursor has started.

   function Has_Element (Position : Cursor) return Boolean;
   --  False once the text has ended.

   procedure Next (Position : in out Cursor);
   --  Move to the next code point. There is no going back. Raises
   --  Format_Error if Source's bytes aren't UTF-8: an overlong form, a
   --  surrogate, a code point past 16#10_FFFF#, a byte that can't start
   --  a sequence, and a sequence cut short, by another byte or by the
   --  stream's end.

   function Element (Position : Cursor) return Code_Point
     with Pre => Has_Element (Position);
   --  The current code point.

   ------------
   -- Writer --
   ------------

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited private;
   --  Text written to Target, as UTF-8: whole code points, kept until
   --  Capacity is full. A code point is never split between two writes.

   procedure Put
     (Item  : in out Writer;
      Value : Code_Point);

   procedure Put
     (Item : in out Writer;
      Text : Wide_Wide_String);
   --  Each character of Text. Raises Constraint_Error, and puts none of
   --  them, if one of them isn't a Code_Point.

   procedure Flush (Item : in out Writer);
   --  Send what Item holds. A command's main does this when the command
   --  returns. Text has no header, so empty text sends nothing.

private

   use System.Storage_Elements;

   type Cursor
     (Source   : not null access
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Buffer  : Storage_Array (1 .. Capacity);
         Next    : Storage_Offset := 1;
         Last    : Storage_Offset := 0;
         --  The bytes read and not yet decoded are Buffer (Next .. Last).
         Ended   : Boolean := False;
         --  Source has no more.
         Started : Boolean := False;
         Present : Boolean := False;
         --  There is a current code point, Current.
         Current : Code_Point := ' ';
         Decoder : Rose.UTF_8.Decoder;
      end record;

   type Writer
     (Target   : not null access
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Capacity : System.Storage_Elements.Storage_Count)
   is tagged limited
      record
         Buffer : Storage_Array (1 .. Capacity);
         Last   : Storage_Offset := 0;
      end record;

end Rose.Lists.Code_Points;
