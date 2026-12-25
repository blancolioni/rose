with Ada.Text_IO;

with Interfaces;

with System.Storage_Elements;

with Rose.Words;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Text.Lines.Client;

package body Tree_Contract is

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

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   Deep_Text   : constant String := "deep" & LF;
   Readme_Text : constant String :=
     "first line" & LF & "second line" & CR & LF & "third";
   Hello_Text  : constant String := "hello, world" & LF;

   Line_Total : constant := 200;
   --  The lines of lines.txt, "line N" for N from 1.

   Noise_Seed : constant Unsigned_32 := 1932;
   --  Byte N of noise.bin, from 0, is the low byte of step N + 1 of the
   --  32-bit xorshift generator (13, 17, 5) from Noise_Seed. Byte N of
   --  pattern.bin is (N / 4096) mod 256.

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

   function Text_Of (Item : Content) return String;
   --  The bytes of a text file.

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

end Tree_Contract;
