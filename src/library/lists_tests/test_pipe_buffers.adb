with Ada.Streams;
with Ada.Text_IO;

with Rose.Pipe_Buffers;

package body Test_Pipe_Buffers is

   use Ada.Streams;
   use Rose.Pipe_Buffers;

   function Bytes
     (Count : Stream_Element_Offset;
      First : Stream_Element := 0)
      return Stream_Element_Array;
   --  Count bytes, counting up from First, and wrapping.

   -----------
   -- Bytes --
   -----------

   function Bytes
     (Count : Stream_Element_Offset;
      First : Stream_Element := 0)
      return Stream_Element_Array
   is
      Result : Stream_Element_Array (1 .. Count);
      Next   : Stream_Element := First;
   begin
      for Byte of Result loop
         Byte := Next;
         Next := Next + 1;
      end loop;
      return Result;
   end Bytes;

   ---------
   -- Run --
   ---------

   procedure Run (Failures : in out Natural) is

      procedure Check (OK : Boolean; Name : String);

      -----------
      -- Check --
      -----------

      procedure Check (OK : Boolean; Name : String) is
      begin
         if OK then
            Ada.Text_IO.Put_Line ("PASS pipe buffer: " & Name);
         else
            Ada.Text_IO.Put_Line ("FAIL pipe buffer: " & Name);
            Failures := Failures + 1;
         end if;
      end Check;

      Buffer : Pipe_Buffer;
      Into   : Stream_Element_Array (1 .. 10);
      Last   : Stream_Element_Offset;

   begin
      Buffer.Reset;
      Check (Buffer.Used = 0 and then not Buffer.Ended
             and then not Buffer.Closed,
             "a new pipe is empty and open");

      Buffer.Put (Bytes (6));
      Buffer.Take (Into, Last);
      Check (Last = 6 and then Into (1 .. 6) = Bytes (6)
             and then Into (7 .. 10) = (7 .. 10 => 0)
             and then Buffer.Used = 0,
             "a read takes what is held, and zeroes the rest");

      Buffer.Put (Bytes (15));
      Buffer.Take (Into, Last);
      Check (Last = 10 and then Into = Bytes (10) and then Buffer.Used = 5,
             "a read takes as many as fit");
      Buffer.Take (Into, Last);
      Check (Last = 5 and then Into (1 .. 5) = Bytes (5, 10),
             "the next read takes the rest, in order");

      Check (Buffer.Fits (Capacity + 100),
             "an empty pipe takes a write of any length");
      Buffer.Put (Bytes (Capacity - 4));
      Check (Buffer.Fits (4) and then not Buffer.Fits (5),
             "a write fits while the pipe has room for it");

      declare
         Count : Natural := 0;
         Right : Boolean := True;
         Next  : Stream_Element := 0;
         Added : Boolean := False;
      begin
         while Buffer.Used > 0 loop
            Buffer.Take (Into, Last);
            for Byte of Into (1 .. Last) loop
               Right := Right and then Byte = Next;
               Next := Next + 1;
            end loop;
            Count := Count + Natural (Last);
            if not Added and then Count > Capacity / 2 + 10 then
               Buffer.Put
                 (Bytes (100, Stream_Element ((Capacity - 4) mod 256)));
               Added := True;
            end if;
         end loop;
         Check (Right and then Count = Capacity - 4 + 100,
                "bytes come out in order as the buffer is compacted");
      end;

      Buffer.Put (Bytes (3));
      Buffer.End_Stream;
      Check (Buffer.Ended and then Buffer.Used = 3,
             "the stream ends with the bytes still held");
      Buffer.Take (Into, Last);
      Check (Last = 3 and then Buffer.Used = 0 and then Buffer.Ended,
             "the bytes held are read after the end");

      Buffer.Reset;
      Buffer.Put (Bytes (8));
      Buffer.Close;
      Check (Buffer.Closed and then Buffer.Used = 0,
             "closing drops what is held");

      Buffer.Reset;
      Check (Buffer.Used = 0 and then not Buffer.Ended
             and then not Buffer.Closed,
             "a reset pipe is new");
   end Run;

end Test_Pipe_Buffers;
