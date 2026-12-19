with Ada.Streams;

package Rose.Lists.Appends is

   --  A list appended to a list (#1755): the records of a list that a
   --  writer appends to a list of the same record go after the list's
   --  own, without the second header, so the bytes stay one list (ADR
   --  0048, section 7). A writer gives its bytes in whatever pieces it
   --  likes, so the header it writes first can arrive in several, and
   --  its records can start in the piece that ends it. The records
   --  command's writers append so (File_Store).

   type Header_Match is (Partial, Matched, Different);

   function Match
     (Header   : Ada.Streams.Stream_Element_Array;
      Incoming : Ada.Streams.Stream_Element_Array)
      return Header_Match;
   --  How Incoming, what a writer has written so far, compares with
   --  Header, the whole header of the list that it appends to: Partial
   --  if Incoming is shorter than Header and starts it, Matched if
   --  Incoming starts with all of Header, and its records follow, and
   --  Different if a byte of Incoming differs from Header's. A list of
   --  another record differs, and so does one of the same record whose
   --  field table isn't the same, or bytes that aren't a list.

end Rose.Lists.Appends;
