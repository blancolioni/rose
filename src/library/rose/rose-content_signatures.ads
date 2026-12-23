with Rose.Words;

package Rose.Content_Signatures is

   --  What a file of a kind holds near its start or its end (#2027): some
   --  bytes found within a window of the file's first or last bytes, such
   --  as a zip archive's end of central directory record. A signature
   --  only suggests a kind, for a hint to the user: nothing takes a
   --  file's kind from its contents (ADR 0047; ADR 0074, section 9).

   type Window_End is (At_Start, At_End);

   type Signature (Length : Positive) is
      record
         Bytes  : String (1 .. Length);
         Within : Window_End;
         Window : Rose.Words.Word_64;
      end record;
   --  Bytes, each Character'Pos a byte, are found in the first Window
   --  bytes of the file if Within is At_Start, or in its last Window
   --  bytes if Within is At_End.

   Piece_Size : constant := 4096;
   --  The most that Found reads at once.

   generic
      with procedure Read
        (Offset : Rose.Words.Word_64;
         Data   : out String;
         Last   : out Natural);
      --  Read the file's bytes from Offset into Data, each Character'Pos
      --  a byte. Last is the index of the last byte read, which is
      --  Data'Last unless the file ends first.
   function Found
     (Item : Signature;
      Size : Rose.Words.Word_64)
      return Boolean;
   --  Whether Item's bytes are within its window of a file of Size bytes,
   --  which Read reads. Found reads no more of the file than the window,
   --  in pieces of at most Piece_Size bytes, and finds the bytes when
   --  they lie across two pieces.

end Rose.Content_Signatures;
