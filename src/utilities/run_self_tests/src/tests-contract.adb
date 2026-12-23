with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Interfaces;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Core.Count_File_Client;
with Rose.Core.Zip_View_Client;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive.Client;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Counted_File.Client;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Viewing_Kind_Table.Client;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Text.Lines.Client;

with Tests.Registry;

package body Tests.Contract is

   use Ada.Streams;
   use Interfaces;
   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_64;
   use type Rose.Interfaces.Common.Tree.Entry_Kind;
   use type Rose.Interfaces.Core.Units.Time;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Directory renames Rose.Interfaces.Files.Directory;
   package Tree renames Rose.Interfaces.Common.Tree;
   package Writers renames Rose.Interfaces.Streams.Releasable_Writer.Client;

   subtype Directory_Class is Directory.Directory_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;
   subtype Writable_Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;

   Library_Archive : constant String :=
     "//library/rose-core-tests/contract.zip";
   --  The tree, as scripts/make-contract-zip writes it.

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   type Content is (Deep, Readme, Hello, Lines, Noise, Pattern);
   --  What a file of the tree holds: docs/notes/deep.txt,
   --  docs/readme.txt, hello.txt, lines.txt, noise.bin and pattern.bin.

   Deep_Text   : constant String := "deep" & LF;
   Readme_Text : constant String :=
     "first line" & LF & "second line" & CR & LF & "third";
   Hello_Text  : constant String := "hello, world" & LF;

   Line_Total : constant := 200;
   --  The lines of lines.txt, "line N" for N from 1.

   Noise_Size   : constant := 4_194_304;
   Pattern_Size : constant := 524_288;
   Noise_Seed   : constant Unsigned_32 := 1932;
   --  Byte N of noise.bin, from 0, is the low byte of step N + 1 of the
   --  32-bit xorshift generator (13, 17, 5) from Noise_Seed. Byte N of
   --  pattern.bin is (N / 4096) mod 256.

   Piece_Size : constant := 1024;
   --  The bytes of each write, which carries no more than the invocation
   --  buffer.

   Read_Size : constant := 4096;
   --  The bytes of each read.

   Restart_Interval : constant := 1_048_576;
   Block_Size       : constant := 8_192;
   --  The zip library keeps a point to restart inflating from every
   --  Restart_Interval bytes of an entry (ADR 0074, section 5), and the
   --  viewer reads its source in blocks of Block_Size bytes.

   Seek_Bound : constant := Restart_Interval + Read_Size + 3 * Block_Size;
   --  The most bytes of the archive that a seek in noise.bin and a read
   --  after it may take, once the file has been read to its end: from a
   --  restart point to the end of the read, which noise.bin's bytes,
   --  which hardly compress, make about as long in the archive as it is
   --  inflated, in whole blocks, with one block more for the entry's
   --  header. The seeks that Cost_Is_Bounded makes are at least twice as
   --  far into the file, so inflating from its start would take at least
   --  twice as much, and up to four times.

   Noise_State : Unsigned_32 := Noise_Seed;
   Noise_Next  : Natural := 0;
   --  The generator, which gives byte Noise_Next of noise.bin next.

   type Name_Array is array (Positive range <>) of access constant String;

   Docs_Name    : aliased constant String := "docs";
   Hello_Name   : aliased constant String := "hello.txt";
   Lines_Name   : aliased constant String := "lines.txt";
   Noise_Name   : aliased constant String := "noise.bin";
   Pattern_Name : aliased constant String := "pattern.bin";
   Notes_Name   : aliased constant String := "notes";
   Readme_Name  : aliased constant String := "readme.txt";
   Deep_Name    : aliased constant String := "deep.txt";

   Root_Names : constant Name_Array :=
     (Docs_Name'Access, Hello_Name'Access, Lines_Name'Access,
      Noise_Name'Access, Pattern_Name'Access);
   Docs_Names : constant Name_Array := (Notes_Name'Access, Readme_Name'Access);
   Notes_Names : constant Name_Array := (1 => Deep_Name'Access);

   function Run
     (Bank      : Rose.Capabilities.Capability;
      View_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  The test, with its processes in Bank, apart from the view's, which
   --  are in View_Bank.

   procedure Build_Tree (Top : in out Writable_Directory_Class);
   --  Make the tree in Top, its entries in the order that a directory
   --  lists them, by the bytes of their names.

   function Check
     (Root_Cap : Rose.Capabilities.Capability;
      Name     : String)
      return Boolean;
   --  Check the tree whose Directory interface is Root_Cap. Name says
   --  which it is when a check fails.

   function Copy_Archive
     (First, Second : in out Writable_File_Class)
      return Boolean;
   --  Write the bytes of Library_Archive to First and Second.

   function Cost_Is_Bounded
     (Root    : in out Directory_Class;
      Counted : Rose.Capabilities.Capability)
      return Boolean;
   --  Read noise.bin in Root, a view of the Counted_File Counted, to its
   --  end, and then check what each seek costs.

   procedure Close (File : in out File_Class);
   procedure Close (Item : in out Directory_Class);
   --  Delete the caps of a client that a call returned.

   function Directory_Is_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Names  : Name_Array)
      return Boolean;
   --  Whether the entry Index of Parent is a directory, whose entries
   --  are Names.

   function Entries_Are
     (Item  : in out Directory_Class;
      Names : Name_Array)
      return Boolean;
   --  Whether the entries of Item are Names, in that order, each found by
   --  its name, and nothing after them.

   procedure Expected
     (Item   : Content;
      Offset : Natural;
      Into   : out Stream_Element_Array);
   --  The bytes of Item from Offset.

   function Fail (Message : String) return Boolean;
   --  Put Message, and return False.

   function File_Is_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean;
   --  Whether the entry Index of Parent is a file of Item, with the size
   --  and times of its entry, which reads Item's bytes to its end, and
   --  nothing after.

   function Gives_No_Directory
     (Parent : in out Directory_Class;
      Index  : Positive)
      return Boolean;
   function Gives_No_File
     (Parent : in out Directory_Class;
      Index  : Positive)
      return Boolean;
   --  Whether asking Parent for the directory or the file Index gives a
   --  null cap, or fails.

   function Line_Fails
     (Item  : in out Rose.Interfaces.Text.Lines.Client.Lines_Client;
      Index : Positive)
      return Boolean;
   --  Whether asking Item for line Index fails.

   function Lines_Are_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean;
   --  Whether the lines of the file Index of Parent are those of Item,
   --  Readme or Lines.

   function Lines_Text return String;
   --  The bytes of lines.txt.

   function Other_Case (Name : String) return String;
   --  Name with the case of each ASCII letter changed. Every name in the
   --  tree has a letter, so the result is never Name.

   function Matches
     (Item   : Content;
      Offset : Natural;
      Data   : Stream_Element_Array)
      return Boolean;
   --  Whether Data is the bytes of Item from Offset.

   procedure Next_Noise (Byte : out Stream_Element);
   --  The next byte of noise.bin.

   function Seeks_Are_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean;
   --  Whether seeks in the file Index of Parent, of Item, forwards and
   --  backwards, across the restart interval, to its last byte and past
   --  its end, read Item's bytes.

   function Size_Of (Item : Content) return Natural;
   --  The bytes of Item.

   function Text_Of (Item : Content) return String;
   --  The bytes of a text file.

   procedure Write_Content
     (File : in out Writable_File_Class;
      Item : Content);
   --  Write the bytes of Item to File, through one writer.

   ----------------
   -- Build_Tree --
   ----------------

   procedure Build_Tree (Top : in out Writable_Directory_Class) is

      procedure Add
        (Parent : in out Writable_Directory_Class;
         Name   : String;
         Item   : Content);
      --  Make the file Name in Parent, of Item.

      ---------
      -- Add --
      ---------

      procedure Add
        (Parent : in out Writable_Directory_Class;
         Name   : String;
         Item   : Content)
      is
         File : Writable_File_Class := Parent.Create_File (Name);
      begin
         Write_Content (File, Item);
      end Add;

   begin
      declare
         Docs  : Writable_Directory_Class := Top.Create_Directory ("docs");
         Notes : Writable_Directory_Class := Docs.Create_Directory ("notes");
      begin
         Add (Notes, "deep.txt", Deep);
         Add (Docs, "readme.txt", Readme);
      end;

      Add (Top, "hello.txt", Hello);
      Add (Top, "lines.txt", Lines);
      Add (Top, "noise.bin", Noise);
      Add (Top, "pattern.bin", Pattern);
   end Build_Tree;

   -----------
   -- Check --
   -----------

   function Check
     (Root_Cap : Rose.Capabilities.Capability;
      Name     : String)
      return Boolean
   is
      Root : Directory.Client.Directory_Client;

      function Failed (Message : String) return Boolean
      is (Fail (" (" & Name & "): " & Message));

   begin
      Root.Open (Root_Cap);

      if not Entries_Are (Root, Root_Names) then
         return Failed ("the root's entries are wrong");
      end if;

      if Root.Entry_Kind_Of (1) /= Tree.Branch
        or else Root.Entry_File_Kind (1) /= Directory.Directory
        or else Root.Entry_Size (1) /= 0
        or else (for some I in 2 .. 5 =>
                   Root.Entry_Kind_Of (I) /= Tree.Leaf
                   or else Root.Entry_File_Kind (I)
                     /= Directory.Ordinary_File)
        or else Root.Entry_Size (2) /= Storage_Count (Size_Of (Hello))
        or else Root.Entry_Size (4) /= Noise_Size
        or else Root.Entry_Size (5) /= Pattern_Size
      then
         return Failed ("the root's entries' kinds or sizes are wrong");
      end if;

      --  The wrong kind of entry, or none, gives nothing.

      if not Gives_No_Directory (Root, 2)
        or else not Gives_No_Directory (Root, 6)
        or else not Gives_No_File (Root, 1)
        or else not Gives_No_File (Root, 6)
      then
         return Failed ("an entry of the wrong kind, or none, was given");
      end if;

      declare
         Docs : Directory_Class := Root.Get_Directory (1);
      begin
         if not Directory_Is_Right (Docs, 1, Notes_Names) then
            return Failed ("docs/notes is wrong");
         end if;

         if not Entries_Are (Docs, Docs_Names)
           or else Docs.Entry_Kind_Of (1) /= Tree.Branch
           or else Docs.Entry_Kind_Of (2) /= Tree.Leaf
         then
            return Failed ("docs is wrong");
         end if;

         declare
            Notes : Directory_Class := Docs.Get_Directory (1);
         begin
            if not File_Is_Right (Notes, 1, Deep) then
               return Failed ("docs/notes/deep.txt is wrong");
            end if;
            Close (Notes);
         end;

         if not File_Is_Right (Docs, 2, Readme)
           or else not Lines_Are_Right (Docs, 2, Readme)
         then
            return Failed ("docs/readme.txt is wrong");
         end if;
         Close (Docs);
      end;

      if not File_Is_Right (Root, 2, Hello) then
         return Failed ("hello.txt is wrong");
      elsif not File_Is_Right (Root, 3, Lines)
        or else not Lines_Are_Right (Root, 3, Lines)
      then
         return Failed ("lines.txt is wrong");
      elsif not File_Is_Right (Root, 4, Noise)
        or else not Seeks_Are_Right (Root, 4, Noise)
      then
         return Failed ("noise.bin is wrong");
      elsif not File_Is_Right (Root, 5, Pattern)
        or else not Seeks_Are_Right (Root, 5, Pattern)
      then
         return Failed ("pattern.bin is wrong");
      end if;

      return True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Failed ("a call failed");
   end Check;

   -----------
   -- Close --
   -----------

   procedure Close (File : in out File_Class) is
   begin
      Rose.Interfaces.Files.File.Client.Close
        (Rose.Interfaces.Files.File.Client.File_Client (File));
   end Close;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Directory_Class) is
   begin
      Directory.Client.Close (Directory.Client.Directory_Client (Item));
   end Close;

   -------------------
   -- Contract_Test --
   -------------------

   --  The view's bank is destroyed first, which ends the view and the
   --  counter, and then the test's.

   function Contract_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      View_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Contract test");
      Result := Run (Test_Bank.Bank_Cap, View_Bank.Bank_Cap);
      View_Bank.Destroy;
      Test_Bank.Destroy;
      return Result;
   end Contract_Test;

   ------------------
   -- Copy_Archive --
   ------------------

   function Copy_Archive
     (First, Second : in out Writable_File_Class)
      return Boolean
   is
      Archive       : Ada.Streams.Stream_IO.File_Type;
      First_Opened  : Writer_Class := First.Rewrite;
      Second_Opened : Writer_Class := Second.Rewrite;
      First_Writer  : Writers.Releasable_Writer_Client;
      Second_Writer : Writers.Releasable_Writer_Client;
      Piece         : Stream_Element_Array (1 .. Piece_Size);
      Last          : Stream_Element_Offset;
   begin
      First_Writer.Open (First_Opened.Releasable_Writer_Cap);
      Second_Writer.Open (Second_Opened.Releasable_Writer_Cap);
      Ada.Streams.Stream_IO.Open
        (Archive, Ada.Streams.Stream_IO.In_File, Library_Archive);
      loop
         Ada.Streams.Stream_IO.Read (Archive, Piece, Last);
         exit when Last < Piece'First;
         First_Writer.Write (Piece (Piece'First .. Last));
         Second_Writer.Write (Piece (Piece'First .. Last));
      end loop;
      Ada.Streams.Stream_IO.Close (Archive);
      First_Writer.Close;
      Second_Writer.Close;
      return True;
   exception
      when Ada.IO_Exceptions.Name_Error =>
         return Fail (": no " & Library_Archive);
   end Copy_Archive;

   ---------------------
   -- Cost_Is_Bounded --
   ---------------------

   function Cost_Is_Bounded
     (Root    : in out Directory_Class;
      Counted : Rose.Capabilities.Capability)
      return Boolean
   is
      Targets : constant array (Positive range <>) of Natural :=
        (Noise_Size - Read_Size,
         2 * Restart_Interval + 100,
         4 * Restart_Interval - Restart_Interval / 4,
         3 * Restart_Interval - 1,
         3 * Restart_Interval);
      --  Back from the end, back again, forward, back to just before a
      --  restart point, and to the point.

      Counter : Rose.Interfaces.Counted_File.Client.Counted_File_Client;
      File    : File_Class := Root.Get_Ordinary_File (4);
      Opened  : Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class := File.Open_Seekable_Reader;
      Reader  : Rose.Interfaces.Streams.Seekable_Reader.Client
        .Seekable_Reader_Client;
      Buffer  : Stream_Element_Array (1 .. Read_Size);
      Last    : Stream_Element_Offset;
      Before  : Rose.Words.Word_64;
   begin
      Counter.Open (Counted);
      Reader.Open (Opened.Seekable_Reader_Cap);

      --  The first read is the whole file, which leaves the restart
      --  points behind it, and reads at least most of it from the
      --  archive, or the counter isn't counting.

      Before := Counter.Bytes_Read;
      loop
         Reader.Read (Buffer, Last);
         exit when Last < Buffer'First;
      end loop;

      if Counter.Bytes_Read - Before < Noise_Size * 3 / 4 then
         return Fail
           (": reading noise.bin read"
            & Rose.Words.Word_64'Image (Counter.Bytes_Read - Before)
            & " bytes of the archive");
      end if;

      for Target of Targets loop
         Before := Counter.Bytes_Read;
         Reader.Seek (Rose.Words.Word_64 (Target));
         Reader.Read (Buffer, Last);
         if Last /= Buffer'Last
           or else not Matches (Noise, Target, Buffer)
         then
            return Fail (": a seek in a view reads wrong");
         elsif Counter.Bytes_Read - Before > Seek_Bound then
            return Fail
              (": a seek to" & Natural'Image (Target)
               & " in a view read"
               & Rose.Words.Word_64'Image (Counter.Bytes_Read - Before)
               & " bytes of the archive");
         end if;
      end loop;

      Reader.Close;
      Close (File);
      return True;
   end Cost_Is_Bounded;

   ------------------------
   -- Directory_Is_Right --
   ------------------------

   function Directory_Is_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Names  : Name_Array)
      return Boolean
   is
      Item  : Directory_Class := Parent.Get_Directory (Index);
      Right : Boolean;
   begin
      Right := Parent.Entry_Kind_Of (Index) = Tree.Branch
        and then Parent.Entry_File_Kind (Index) = Directory.Directory
        and then Item.Directory_Cap /= Rose.Capabilities.Null_Capability
        and then Entries_Are (Item, Names);
      if Item.Directory_Cap /= Rose.Capabilities.Null_Capability then
         Close (Item);
      end if;
      return Right;
   end Directory_Is_Right;

   -----------------
   -- Entries_Are --
   -----------------

   function Entries_Are
     (Item  : in out Directory_Class;
      Names : Name_Array)
      return Boolean
   is
      After : constant Positive := Names'Last + 1;
   begin
      if Item.Entry_Count /= Names'Length
        or else Item.Entry_Name (After) /= ""
        or else Item.Entry_Kind_Of (After) /= Tree.Other
        or else Item.Find_Entry ("nothing") /= 0
      then
         return False;
      end if;

      for I in Names'Range loop
         if Item.Entry_Name (I) /= Names (I).all
           or else Item.Find_Entry (Names (I).all) /= I
           or else Item.Find_Entry (Other_Case (Names (I).all)) /= 0
         then
            return False;
         end if;
      end loop;

      return True;
   end Entries_Are;

   --------------
   -- Expected --
   --------------

   procedure Expected
     (Item   : Content;
      Offset : Natural;
      Into   : out Stream_Element_Array)
   is
   begin
      case Item is
         when Deep | Readme | Hello | Lines =>
            declare
               Text  : constant String := Text_Of (Item);
               First : constant Positive := Text'First + Offset;
            begin
               for I in Into'Range loop
                  Into (I) :=
                    Character'Pos
                      (Text (First + Natural (I - Into'First)));
               end loop;
            end;

         when Noise =>
            if Offset < Noise_Next then
               Noise_State := Noise_Seed;
               Noise_Next := 0;
            end if;

            declare
               Skipped : Stream_Element;
            begin
               while Noise_Next < Offset loop
                  Next_Noise (Skipped);
               end loop;
            end;

            for Byte of Into loop
               Next_Noise (Byte);
            end loop;

         when Pattern =>
            for I in Into'Range loop
               Into (I) :=
                 Stream_Element
                   (((Offset + Natural (I - Into'First)) / 4096) mod 256);
            end loop;
      end case;
   end Expected;

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

   -------------------
   -- File_Is_Right --
   -------------------

   function File_Is_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean
   is
      Size : constant Natural := Size_Of (Item);
      File : File_Class := Parent.Get_Ordinary_File (Index);

      function Reads_Right return Boolean;
      --  Whether File reads Item's bytes to its end, and nothing after.

      -----------------
      -- Reads_Right --
      -----------------

      function Reads_Right return Boolean is
         Opened : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := File.Open_Reader;
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Buffer : Stream_Element_Array (1 .. Read_Size);
         Last   : Stream_Element_Offset;
         Offset : Natural := 0;
         Right  : Boolean := True;
      begin
         Reader.Open (Opened.Releasable_Reader_Cap);
         loop
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            if Offset + Natural (Last) > Size
              or else not Matches (Item, Offset, Buffer (1 .. Last))
            then
               Right := False;
               exit;
            end if;
            Offset := Offset + Natural (Last);
         end loop;

         Right := Right and then Offset = Size;
         Reader.Close;
         return Right;
      end Reads_Right;

      Right : Boolean;
   begin
      if File.File_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Right := Parent.Entry_Kind_Of (Index) = Tree.Leaf
        and then File.Size = Storage_Count (Size)
        and then Parent.Entry_Size (Index) = File.Size
        and then Parent.Entry_Created (Index) = File.Created
        and then Parent.Entry_Modified (Index) = File.Modified
        and then File.Created <= File.Modified
        and then Reads_Right;
      Close (File);
      return Right;
   end File_Is_Right;

   ------------------------
   -- Gives_No_Directory --
   ------------------------

   function Gives_No_Directory
     (Parent : in out Directory_Class;
      Index  : Positive)
      return Boolean
   is
   begin
      declare
         Item : Directory_Class := Parent.Get_Directory (Index);
      begin
         return Item.Directory_Cap = Rose.Capabilities.Null_Capability;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Gives_No_Directory;

   -------------------
   -- Gives_No_File --
   -------------------

   function Gives_No_File
     (Parent : in out Directory_Class;
      Index  : Positive)
      return Boolean
   is
   begin
      declare
         Item : File_Class := Parent.Get_Ordinary_File (Index);
      begin
         return Item.File_Cap = Rose.Capabilities.Null_Capability;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Gives_No_File;

   ----------------
   -- Line_Fails --
   ----------------

   function Line_Fails
     (Item  : in out Rose.Interfaces.Text.Lines.Client.Lines_Client;
      Index : Positive)
      return Boolean
   is
   begin
      declare
         Line : constant String := Item.Get_Line (Index);
         pragma Unreferenced (Line);
      begin
         return False;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Line_Fails;

   ---------------------
   -- Lines_Are_Right --
   ---------------------

   --  A file's lines are asked for out of order, and then in order. The
   --  file's own client gives its only cap to the client of its lines,
   --  which deletes it when it is closed.

   function Lines_Are_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean
   is
      function Line (N : Positive) return String
      is ("line" & Positive'Image (N));

      File  : File_Class := Parent.Get_Ordinary_File (Index);
      Text  : Rose.Interfaces.Text.Lines.Client.Lines_Client;
      Right : Boolean;
   begin
      Text.Open (File.File_Cap);
      if Item = Readme then
         Right := Text.Line_Count = 3
           and then Text.Get_Line (2) = "second line"
           and then Text.Get_Line (1) = "first line"
           and then Text.Get_Line (3) = "third"
           and then Line_Fails (Text, 4);
      else
         Right := Text.Line_Count = Line_Total
           and then Text.Get_Line (130) = Line (130)
           and then Text.Get_Line (1) = Line (1)
           and then Text.Get_Line (Line_Total) = Line (Line_Total)
           and then Text.Get_Line (64) = Line (64)
           and then Line_Fails (Text, Line_Total + 1)
           and then (for all N in 60 .. 70 => Text.Get_Line (N) = Line (N));
      end if;
      Text.Close;
      return Right;
   end Lines_Are_Right;

   ----------------
   -- Lines_Text --
   ----------------

   function Lines_Text return String is
      function Image (N : Positive) return String;

      -----------
      -- Image --
      -----------

      function Image (N : Positive) return String is
         Text : constant String := Positive'Image (N);
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Image;

      Length : Natural := 0;
   begin
      for N in 1 .. Line_Total loop
         Length := Length + 6 + Image (N)'Length;
      end loop;

      return Text : String (1 .. Length) do
         declare
            Next : Positive := 1;
         begin
            for N in 1 .. Line_Total loop
               declare
                  Line : constant String := "line " & Image (N) & LF;
               begin
                  Text (Next .. Next + Line'Length - 1) := Line;
                  Next := Next + Line'Length;
               end;
            end loop;
         end;
      end return;
   end Lines_Text;

   -------------
   -- Matches --
   -------------

   function Matches
     (Item   : Content;
      Offset : Natural;
      Data   : Stream_Element_Array)
      return Boolean
   is
      Wanted : Stream_Element_Array (Data'Range);
   begin
      Expected (Item, Offset, Wanted);
      return Wanted = Data;
   end Matches;

   ----------------
   -- Next_Noise --
   ----------------

   procedure Next_Noise (Byte : out Stream_Element) is
   begin
      Noise_State := Noise_State xor Shift_Left (Noise_State, 13);
      Noise_State := Noise_State xor Shift_Right (Noise_State, 17);
      Noise_State := Noise_State xor Shift_Left (Noise_State, 5);
      Noise_Next := Noise_Next + 1;
      Byte := Stream_Element (Noise_State and 16#FF#);
   end Next_Noise;

   ----------------
   -- Other_Case --
   ----------------

   function Other_Case (Name : String) return String is
      Result : String := Name;
      Shift  : constant := Character'Pos ('a') - Character'Pos ('A');
   begin
      for Ch of Result loop
         if Ch in 'a' .. 'z' then
            Ch := Character'Val (Character'Pos (Ch) - Shift);
         elsif Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + Shift);
         end if;
      end loop;
      return Result;
   end Other_Case;

   ---------
   -- Run --
   ---------

   function Run
     (Bank      : Rose.Capabilities.Capability;
      View_Bank : Rose.Capabilities.Capability)
      return Boolean
   is
      Kinds : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank, Viewing => True);
      Table : Rose.Interfaces.Files.Viewing_Kind_Table.Client
        .Viewing_Kind_Table_Client;
      Top   : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;
   begin
      if Tests.Registry.Tests_Library = Rose.Capabilities.Null_Capability
      then
         return Fail (": no directory for Core.Tests_Library");
      elsif Kinds = Rose.Capabilities.Null_Capability then
         return Fail (": no kinds server");
      elsif not Tests.Registry.Has_Command ("count_file") then
         return Fail (": no count_file");
      end if;

      Table.Open (Kinds);
      Top.Open (Tests.Registry.Launch_Directory (Bank, Table.Kind_Table_Cap));
      if Top.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         return Fail (": no directory");
      end if;

      declare
         Tree_Top : Writable_Directory_Class := Top.Create_Directory ("tree");
         Kind_Zip : Writable_File_Class :=
           Top.Create_File_Of_Kind ("kind.zip", Tests.Registry.Zip_Kind);
         Plain    : Writable_File_Class := Top.Create_File ("plain.zip");
         Archive  : Rose.Interfaces.Archives.Zip_Archive.Client
           .Zip_Archive_Client;
      begin
         Build_Tree (Tree_Top);
         if not Copy_Archive (Kind_Zip, Plain) then
            return False;
         end if;

         --  The directory command.

         if not Check (Tree_Top.Directory_Cap, "directory") then
            return False;
         end if;

         --  A file of the zip kind.

         Archive.Open (Kind_Zip.File_Cap);
         if not Check (Archive.Directory_Cap, "zip file") then
            return False;
         end if;

         --  A view of an ordinary file, which the viewer reads through
         --  the counter.

         declare
            Viewer   : Rose.Interfaces.Processes.Launch.Launch_Object'Class
              := Table.View_For (Tests.Registry.Zip_Kind);
            Endpoint : Rose.Capabilities.Capability;
            Counted  : Rose.Capabilities.Capability;
            View     : Rose.Capabilities.Capability;
            Viewed   : Rose.Interfaces.Archives.Zip_Archive.Client
              .Zip_Archive_Client;
         begin
            Endpoint :=
              Tests.Registry.Launcher ("count_file").Launch_Command
                (View_Bank);
            if Endpoint = Rose.Capabilities.Null_Capability then
               return Fail (": count_file didn't launch");
            end if;

            Rose.Core.Count_File_Client.Call
              (Endpoint        => Endpoint,
               Create_Endpoint => Tests.Registry.Create_Endpoint,
               Source          => Plain.File_Cap,
               Counted         => Counted);

            Endpoint := Viewer.Launch_Command (View_Bank);
            if Endpoint = Rose.Capabilities.Null_Capability then
               return Fail (": the viewer didn't launch");
            end if;

            Rose.Core.Zip_View_Client.Call
              (Endpoint        => Endpoint,
               Create_Endpoint => Tests.Registry.Create_Endpoint,
               Source          => Counted,
               Archive         => View);
            Viewed.Open (View);

            if not Check (Viewed.Directory_Cap, "view") then
               return False;
            end if;

            declare
               Root : Directory.Client.Directory_Client;
            begin
               Root.Open (Viewed.Directory_Cap);
               if not Cost_Is_Bounded (Root, Counted) then
                  return False;
               end if;
            end;
         end;
      end;

      return True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Fail (": a call failed");
   end Run;

   ---------------------
   -- Seeks_Are_Right --
   ---------------------

   function Seeks_Are_Right
     (Parent : in out Directory_Class;
      Index  : Positive;
      Item   : Content)
      return Boolean
   is
      Size    : constant Natural := Size_Of (Item);
      Targets : constant array (Positive range <>) of Natural :=
        (Size / 2 + 7,
         Size / 4 - 100,
         Natural'Min (Restart_Interval, Size / 2) - Read_Size / 2,
         Size - Read_Size,
         10,
         Size * 3 / 4 - 1,
         Size - 1);
      --  Forward, back, astride a restart point in a file large enough to
      --  have one, to the end, back to the start, forward again, and to
      --  the last byte.

      File   : File_Class := Parent.Get_Ordinary_File (Index);
      Opened : Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class := File.Open_Seekable_Reader;
      Reader : Rose.Interfaces.Streams.Seekable_Reader.Client
        .Seekable_Reader_Client;
      Buffer : Stream_Element_Array (1 .. Read_Size);
      Last   : Stream_Element_Offset;
      Right  : Boolean := True;
   begin
      Reader.Open (Opened.Seekable_Reader_Cap);

      for Target of Targets loop
         declare
            Count : constant Stream_Element_Offset :=
              Stream_Element_Offset (Natural'Min (Read_Size, Size - Target));
         begin
            Reader.Seek (Rose.Words.Word_64 (Target));
            Reader.Read (Buffer, Last);
            if Last /= Count
              or else not Matches (Item, Target, Buffer (1 .. Last))
            then
               Right := False;
               exit;
            end if;
         end;
      end loop;

      --  At the end, and past it, there is nothing to read.

      if Right then
         Reader.Read (Buffer, Last);
         Right := Last < Buffer'First;
      end if;

      if Right then
         Reader.Seek (Rose.Words.Word_64 (Size) + 100_000);
         Reader.Read (Buffer, Last);
         Right := Last < Buffer'First;
      end if;

      Reader.Close;
      Close (File);
      return Right;
   end Seeks_Are_Right;

   -------------
   -- Size_Of --
   -------------

   function Size_Of (Item : Content) return Natural is
   begin
      case Item is
         when Noise =>
            return Noise_Size;
         when Pattern =>
            return Pattern_Size;
         when others =>
            return Text_Of (Item)'Length;
      end case;
   end Size_Of;

   -------------
   -- Text_Of --
   -------------

   function Text_Of (Item : Content) return String is
   begin
      case Item is
         when Deep =>
            return Deep_Text;
         when Readme =>
            return Readme_Text;
         when Hello =>
            return Hello_Text;
         when Lines =>
            return Lines_Text;
         when Noise | Pattern =>
            return "";
      end case;
   end Text_Of;

   -------------------
   -- Write_Content --
   -------------------

   procedure Write_Content
     (File : in out Writable_File_Class;
      Item : Content)
   is
      Size   : constant Natural := Size_Of (Item);
      Opened : Writer_Class := File.Rewrite;
      Writer : Writers.Releasable_Writer_Client;
      Piece  : Stream_Element_Array (1 .. Piece_Size);
      Offset : Natural := 0;
   begin
      Writer.Open (Opened.Releasable_Writer_Cap);
      while Offset < Size loop
         declare
            Count : constant Natural :=
              Natural'Min (Piece_Size, Size - Offset);
            Last  : constant Stream_Element_Offset :=
              Stream_Element_Offset (Count);
         begin
            Expected (Item, Offset, Piece (1 .. Last));
            Writer.Write (Piece (1 .. Last));
            Offset := Offset + Count;
         end;
      end loop;
      Writer.Close;
   end Write_Content;

end Tests.Contract;
