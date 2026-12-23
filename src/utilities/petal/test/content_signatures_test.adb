with Ada.Text_IO;

with Rose.Content_Signatures;
with Rose.Words;

--  Host test of Rose.Content_Signatures: finding the bytes that suggest a
--  file's kind within a window of its start or its end, as petal does for
--  its hint of a view (#2027).

procedure Content_Signatures_Test is

   use Rose.Content_Signatures;
   use type Rose.Words.Word_64;

   Failures : Natural := 0;

   Max_Size : constant := 100_000;

   Contents : String (1 .. Max_Size) := [others => 'x'];
   Size     : Natural := 0;
   --  The file that Read reads: Contents (1 .. Size).

   Bytes_Read : Natural := 0;
   Lowest     : Natural := Natural'Last;
   Most       : Natural := 0;
   --  How much Found read, from how far into the file, and in how big a
   --  piece at most.

   procedure Read
     (Offset : Rose.Words.Word_64;
      Data   : out String;
      Last   : out Natural);

   function Search is new Found (Read);

   procedure Check
     (Name     : String;
      Item     : Signature;
      Expected : Boolean);
   --  Search the file for Item, and check what it finds, and that it read
   --  no more than the window, in pieces no bigger than Piece_Size.

   procedure Place (Bytes : String; At_Index : Positive);
   --  Put Bytes into the file at At_Index.

   procedure Start (Length : Natural);
   --  Make the file Length bytes of 'x'.

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Item     : Signature;
      Expected : Boolean)
   is
      Window : constant Natural :=
        Natural (Rose.Words.Word_64'Min (Item.Window,
                                         Rose.Words.Word_64 (Size)));
      First  : constant Natural :=
        (if Item.Within = At_Start then 0 else Size - Window);
      Result : Boolean;
   begin
      Bytes_Read := 0;
      Lowest := Natural'Last;
      Most := 0;
      Result := Search (Item, Rose.Words.Word_64 (Size));

      if Result /= Expected then
         Ada.Text_IO.Put_Line
           ("FAIL " & Name & ": found " & Boolean'Image (Result));
         Failures := Failures + 1;
      elsif Bytes_Read > Window
        or else (Bytes_Read > 0 and then Lowest < First)
        or else Most > Piece_Size
      then
         Ada.Text_IO.Put_Line
           ("FAIL " & Name & ": read" & Natural'Image (Bytes_Read)
            & " bytes from" & Natural'Image (Lowest)
            & ", at most" & Natural'Image (Most) & " at once");
         Failures := Failures + 1;
      end if;
   end Check;

   -----------
   -- Place --
   -----------

   procedure Place (Bytes : String; At_Index : Positive) is
   begin
      Contents (At_Index .. At_Index + Bytes'Length - 1) := Bytes;
   end Place;

   ----------
   -- Read --
   ----------

   procedure Read
     (Offset : Rose.Words.Word_64;
      Data   : out String;
      Last   : out Natural)
   is
      From  : constant Natural := Natural (Offset);
      Count : constant Natural :=
        Integer'Max (0, Integer'Min (Data'Length, Size - From));
   begin
      Data (Data'First .. Data'First + Count - 1) :=
        Contents (From + 1 .. From + Count);
      Last := Data'First + Count - 1;
      Bytes_Read := Bytes_Read + Count;
      Lowest := Natural'Min (Lowest, From);
      Most := Natural'Max (Most, Data'Length);
   end Read;

   -----------
   -- Start --
   -----------

   procedure Start (Length : Natural) is
   begin
      Contents := [others => 'x'];
      Size := Length;
   end Start;

   End_Record : constant String :=
     "PK" & Character'Val (5) & Character'Val (6);

   Zip : constant Signature :=
     (Length => 4, Bytes => End_Record, Within => At_End,
      Window => 22 + 65_535);

   Head : constant Signature :=
     (Length => 3, Bytes => "ABC", Within => At_Start, Window => 10);

begin
   Start (0);
   Check ("an empty file", Zip, False);

   Start (3);
   Check ("a file shorter than the signature", Zip, False);

   Start (22);
   Place (End_Record, 1);
   Check ("an empty zip archive", Zip, True);

   Start (90_000);
   Place (End_Record, 90_000 - 21);
   Check ("an end record with no comment", Zip, True);

   Start (90_000);
   Place (End_Record, 90_000 - 21 - 65_535);
   Check ("an end record before the longest comment", Zip, True);

   Start (90_000);
   Place (End_Record, 90_000 - 21 - 65_536);
   Check ("an end record before the window", Zip, False);

   Start (90_000);
   Check ("no end record", Zip, False);

   --  The window is read from its first byte, 90_000 - 65_557, in
   --  pieces of Piece_Size: put the record across the first boundary.

   Start (90_000);
   Place (End_Record, 90_000 - 65_557 + Piece_Size - 1);
   Check ("an end record across two pieces", Zip, True);

   Start (90_000);
   Place (End_Record, 90_000 - 65_557 + Piece_Size - 3);
   Check ("an end record that ends a piece", Zip, True);

   Start (90_000);
   Place ("PK" & Character'Val (5), 90_000 - 65_557 + Piece_Size - 2);
   Check ("most of an end record at the end of a piece", Zip, False);

   Start (90_000);
   Place (End_Record, 90_000 - 3);
   Check ("an end record that ends the file", Zip, True);

   Start (100);
   Place ("ABC", 1);
   Check ("a signature at the start", Head, True);

   Start (100);
   Place ("ABC", 8);
   Check ("a signature that ends the window", Head, True);

   Start (100);
   Place ("ABC", 9);
   Check ("a signature past the window", Head, False);

   Start (100);
   Place ("ABC", 98);
   Check ("a signature at the end, looked for at the start", Head, False);

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("content_signatures_test: all passed");
   else
      Ada.Text_IO.Put_Line
        ("content_signatures_test:" & Natural'Image (Failures) & " failed");
      raise Program_Error;
   end if;
end Content_Signatures_Test;
