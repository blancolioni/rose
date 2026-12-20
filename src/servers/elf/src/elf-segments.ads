with Rose.Formats.ELF;
with Rose.Words;

with Elf.Headers;

package Elf.Segments
  with SPARK_Mode
is

   pragma Assertion_Policy (Ignore);
   --  The contracts are proved (make prove), not executed.

   --  What the loader may trust of an executable's program headers.  An
   --  executable comes from the install media or from the store, so its
   --  headers may be corrupt or hostile: this takes them and the size of
   --  the image, and gives either the segments to load, which lie inside
   --  the image and the address space of a process and do not overlap, or
   --  that the headers are not valid.  The headers may be of either class
   --  (Elf.Headers), and a segment that doesn't fit below the process's
   --  limit, which is below 4 GB (ADR 0069, decision 2), is refused, not
   --  truncated (#1763).

   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;

   Max_Program_Headers : constant := 64;
   --  The most program headers that the loader reads.  Executables have
   --  about seven.

   Elf32_Program_Header_Bytes : constant := 32;
   Elf64_Program_Header_Bytes : constant := 56;
   --  The sizes of the program headers of Rose.Formats.ELF.

   Address_Space : constant Rose.Words.Word_64 := 2 ** 32;

   type Segment is
      record
         File_Offset     : Rose.Words.Word_32 := 0;
         File_Size       : Rose.Words.Word_32 := 0;
         Virtual_Address : Rose.Words.Word_32 := 0;
         Memory_Size     : Rose.Words.Word_32 := 0;
         Readable        : Boolean := False;
         Writable        : Boolean := False;
         Executable      : Boolean := False;
      end record;
   --  The bytes File_Offset .. File_Offset + File_Size - 1 of the image
   --  are the first of the Memory_Size bytes at Virtual_Address; the rest
   --  are zero.

   function Valid
     (Item       : Segment;
      Image_Size : Rose.Words.Word_64;
      Limit      : Rose.Words.Word_64)
      return Boolean
   is (Item.Memory_Size > 0
       and then Item.File_Size <= Item.Memory_Size
       and then Rose.Words.Word_64 (Item.File_Offset)
                + Rose.Words.Word_64 (Item.File_Size) <= Image_Size
       and then Rose.Words.Word_64 (Item.Virtual_Address)
                + Rose.Words.Word_64 (Item.Memory_Size) <= Limit
       and then (Item.Writable or else Item.File_Size > 0));
   --  A segment is inside the image, which is Image_Size bytes, and in the
   --  address space below Limit, without wrapping around.  One that is not
   --  writable is mapped from the image, so it is not empty.

   function Disjoint (Left, Right : Segment) return Boolean
   is (Rose.Words.Word_64 (Left.Virtual_Address)
       + Rose.Words.Word_64 (Left.Memory_Size)
       <= Rose.Words.Word_64 (Right.Virtual_Address)
       or else Rose.Words.Word_64 (Right.Virtual_Address)
               + Rose.Words.Word_64 (Right.Memory_Size)
               <= Rose.Words.Word_64 (Left.Virtual_Address));

   type Segment_Array is array (1 .. Max_Program_Headers) of Segment;

   type Segment_List is
      record
         Count : Natural := 0;
         Items : Segment_Array;
      end record;

   function Valid
     (List       : Segment_List;
      Image_Size : Rose.Words.Word_64;
      Limit      : Rose.Words.Word_64)
      return Boolean
   is (List.Count <= Max_Program_Headers
       and then
         (for all I in 1 .. List.Count =>
            Valid (List.Items (I), Image_Size, Limit))
       and then
         (for all J in 1 .. List.Count =>
            (for all I in 1 .. J - 1 =>
               Disjoint (List.Items (I), List.Items (J)))));

   function Table_Fits
     (Info       : Elf.Headers.Header_Info;
      Image_Size : Rose.Words.Word_64)
      return Boolean
   is (Info.Table_Count <= Max_Program_Headers
       and then Info.Entry_Size
                = (if Info.Class = Rose.Formats.ELF.ELFCLASS64
                   then Elf64_Program_Header_Bytes
                   else Elf32_Program_Header_Bytes)
       and then Info.Table_Offset <= Image_Size
       and then Rose.Words.Word_64 (Info.Table_Count)
                * Rose.Words.Word_64 (Info.Entry_Size)
                <= Image_Size - Info.Table_Offset);
   --  The program headers are all in the image, they have the size of the
   --  image's class, and there are not more than the loader reads.

   function Valid_Entry
     (Item       : Elf.Headers.Program_Entry;
      Image_Size : Rose.Words.Word_64;
      Limit      : Rose.Words.Word_64)
      return Boolean
   is (Item.Memory_Size > 0
       and then Item.File_Size <= Item.Memory_Size
       and then Item.File_Offset < Address_Space
       and then Item.File_Size <= Image_Size
       and then Item.File_Offset <= Image_Size - Item.File_Size
       and then Item.Virtual_Address <= Limit
       and then Item.Memory_Size <= Limit - Item.Virtual_Address
       and then ((Item.Flags and Rose.Formats.ELF.PF_W) /= 0
                 or else Item.File_Size > 0));
   --  A program header of either class whose segment is Valid, with no
   --  sum that wraps around: what it says is checked before it is held in
   --  the 32 bits of a Segment.

   function To_Segment
     (Item : Elf.Headers.Program_Entry)
      return Segment
   is (File_Offset     => Rose.Words.Word_32 (Item.File_Offset),
       File_Size       => Rose.Words.Word_32 (Item.File_Size),
       Virtual_Address => Rose.Words.Word_32 (Item.Virtual_Address),
       Memory_Size     => Rose.Words.Word_32 (Item.Memory_Size),
       Readable        => (Item.Flags and Rose.Formats.ELF.PF_R) /= 0,
       Writable        => (Item.Flags and Rose.Formats.ELF.PF_W) /= 0,
       Executable      => (Item.Flags and Rose.Formats.ELF.PF_X) /= 0)
   with Pre => Item.File_Offset < Address_Space
               and then Item.File_Size <= Item.Memory_Size
               and then Item.Memory_Size < Address_Space
               and then Item.Virtual_Address < Address_Space;

   type Entry_Array is
     array (Positive range <>) of Elf.Headers.Program_Entry;

   procedure Describe
     (Entries    : Entry_Array;
      Image_Size : Rose.Words.Word_64;
      Limit      : Rose.Words.Word_64;
      List       : out Segment_List;
      Success    : out Boolean)
   with Pre  => Entries'Length <= Max_Program_Headers
                and then Limit < Address_Space,
        Post => (if Success then Valid (List, Image_Size, Limit));
   --  The segments of the loadable headers (PT_LOAD), or not Success if
   --  any of them is not Valid_Entry, or overlaps another.

   function Contains
     (List    : Segment_List;
      Address : Rose.Words.Word_64)
      return Boolean
   is (for some I in 1 .. List.Count =>
         List.Items (I).Executable
         and then Address >= Rose.Words.Word_64
                               (List.Items (I).Virtual_Address)
         and then Address < Rose.Words.Word_64
                              (List.Items (I).Virtual_Address)
                            + Rose.Words.Word_64
                                (List.Items (I).Memory_Size))
   with Pre => List.Count <= Max_Program_Headers;
   --  Address, an entry point, is in an executable segment of List.

end Elf.Segments;
