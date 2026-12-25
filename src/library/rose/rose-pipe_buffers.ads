private with Ada.Containers.Vectors;

with Ada.Streams;

package Rose.Pipe_Buffers is

   --  The buffer of a pipe (ADR 0055, section 1; #2054): the bytes
   --  written to it and not yet read, and whether its writer or its
   --  reader has gone. The pipe command serves one, and petal serves its
   --  pipelines' pipes with them. Nothing here waits: a server defers a
   --  write that doesn't Fit, and a read of an empty buffer that hasn't
   --  Ended, and runs them again when the other side has moved.

   Capacity : constant := 16 * 1024;
   --  The most bytes a buffer holds. A write that doesn't fit waits,
   --  unless the buffer is empty: then it is taken whole, however long,
   --  so that a write longer than Capacity doesn't wait for ever.

   type Pipe_Buffer is tagged limited private;

   function Used (Item : Pipe_Buffer) return Natural;
   --  How many bytes are held and not yet read.

   function Ended (Item : Pipe_Buffer) return Boolean;
   --  The writer was released: once the bytes held are read, the stream
   --  has ended, and every read returns nothing.

   function Closed (Item : Pipe_Buffer) return Boolean;
   --  The reader was released: what was held is dropped, and every write
   --  fails.

   function Fits
     (Item   : Pipe_Buffer;
      Length : Ada.Streams.Stream_Element_Offset)
      return Boolean;
   --  A write of Length bytes can be taken now: the buffer is empty, or
   --  has room for them.

   procedure Put
     (Item  : in out Pipe_Buffer;
      Bytes : Ada.Streams.Stream_Element_Array)
     with Pre => not Item.Closed
       and then not Item.Ended
       and then Item.Fits (Bytes'Length);
   --  Hold Bytes, after the bytes held.

   procedure Take
     (Item   : in out Pipe_Buffer;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
     with Pre => Item.Used > 0;
   --  Move as many held bytes as Buffer holds, or as are held, into it,
   --  oldest first; the rest of Buffer is zero.

   procedure End_Stream (Item : in out Pipe_Buffer);
   --  The writer is released.

   procedure Close (Item : in out Pipe_Buffer);
   --  The reader is released: drop what is held.

   procedure Reset (Item : in out Pipe_Buffer);
   --  Empty, with a writer and a reader, as a new pipe's.

private

   package Byte_Vectors is
     new Ada.Containers.Vectors
       (Positive, Ada.Streams.Stream_Element, Ada.Streams."=");

   type Pipe_Buffer is tagged limited
      record
         Held        : Byte_Vectors.Vector;
         Head        : Positive := 1;
         --  The bytes held and not yet read are Held (Head .. Held.Last).
         --  Reading moves Head on, and the bytes before it are dropped
         --  once they are most of Held.
         Writer_Gone : Boolean := False;
         Reader_Gone : Boolean := False;
      end record;

   function Used (Item : Pipe_Buffer) return Natural
   is (Natural (Item.Held.Length) - (Item.Head - 1));

   function Ended (Item : Pipe_Buffer) return Boolean
   is (Item.Writer_Gone);

   function Closed (Item : Pipe_Buffer) return Boolean
   is (Item.Reader_Gone);

end Rose.Pipe_Buffers;
