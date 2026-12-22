with Ada.Streams;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Core.Zip_View_Client;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive.Client;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Rekinding_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Viewing_Kind_Table.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Text.Lines;
with Rose.Interfaces.Text.Lines.Client;

with Tests.Files;
with Tests.Registry;
with Tests.Zip_Data;

package body Tests.Zip is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type System.Storage_Elements.Storage_Count;
   use type Rose.Interfaces.Common.Tree.Entry_Kind;
   use type Rose.Interfaces.Core.Units.Time;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Tree renames Rose.Interfaces.Common.Tree;
   package Directory renames Rose.Interfaces.Files.Directory;

   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   subtype Directory_Class is Directory.Directory_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;

   Pattern_Size : constant := 2_621_440;
   --  The size of pattern.bin, whose byte N is (N / 4096) mod 256.

   Hello_Modified : constant := 1_700_000_000 * 1_000_000_000;

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   function Run_Retype (Bank : Rose.Capabilities.Capability) return Boolean;
   --  Retype_Test, with its processes in Bank.

   function Run_View
     (Bank      : Rose.Capabilities.Capability;
      View_Bank : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class)
      return Boolean;
   --  View_Test, with its processes in Bank, apart from the view's, which
   --  are in View_Bank. The test destroys View_Bank to end the view.

   function Change_Fails
     (Top  : in out Rose.Interfaces.Files.Rekinding_Directory.Client
        .Rekinding_Directory_Client;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id)
      return Boolean;
   --  Whether changing the kind of Name in Top to Kind fails.

   function Starts_As_Archive (File : in out File_Class) return Boolean;
   --  Whether File's bytes start with a zip archive's first signature.

   procedure Write_Archive
     (File : in out Writable_File_Class;
      Data : Stream_Element_Array);
   --  Replace File's bytes with Data, a piece at a time, since a write
   --  carries no more than the invocation buffer.

   function Fail (Message : String) return Boolean;
   --  Put Message, and return False.

   function Tree_Fails (Item : in out Tree.Tree_Object'Class) return Boolean;
   --  Whether asking Item for its entries fails.

   function Line_Fails
     (Item  : in out Rose.Interfaces.Text.Lines.Client.Lines_Client;
      Index : Positive)
      return Boolean;
   --  Whether asking Item for line Index fails.

   function Lines_Are_Right
     (Archive : in out Rose.Interfaces.Archives.Zip_Archive.Client
        .Zip_Archive_Client)
      return Boolean;
   --  The lines of docs/readme.txt and lines.txt.

   function Readers_Are_Right
     (Archive : in out Rose.Interfaces.Archives.Zip_Archive.Client
        .Zip_Archive_Client)
      return Boolean;
   --  A reader of hello.txt, and seeks of a reader of pattern.bin.

   ------------------
   -- Change_Fails --
   ------------------

   function Change_Fails
     (Top  : in out Rose.Interfaces.Files.Rekinding_Directory.Client
        .Rekinding_Directory_Client;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id)
      return Boolean
   is
   begin
      Top.Change_Kind (Name, Kind);
      return False;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Change_Fails;

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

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

   --  The lines of lines.txt are asked for out of order, across the
   --  blocks of its index, and one after another.

   function Lines_Are_Right
     (Archive : in out Rose.Interfaces.Archives.Zip_Archive.Client
        .Zip_Archive_Client)
      return Boolean
   is
      function Expected (N : Positive) return String
      is ("line" & Positive'Image (N));

      Docs        : Directory_Class := Archive.Get_Directory (1);
      Readme_File : File_Class := Docs.Get_Ordinary_File (2);
      Lines_File  : File_Class := Archive.Get_Ordinary_File (3);
      Readme      : Rose.Interfaces.Text.Lines.Client.Lines_Client;
      Lines       : Rose.Interfaces.Text.Lines.Client.Lines_Client;
   begin
      Readme.Open (Readme_File.File_Cap);
      if Readme.Line_Count /= 3
        or else Readme.Get_Line (2) /= "second line"
        or else Readme.Get_Line (1) /= "first line"
        or else Readme.Get_Line (3) /= "third"
        or else not Line_Fails (Readme, 4)
      then
         return Fail (": the lines of a file are wrong");
      end if;

      Lines.Open (Lines_File.File_Cap);
      if Lines.Line_Count /= 200
        or else Lines.Get_Line (130) /= Expected (130)
        or else Lines.Get_Line (1) /= Expected (1)
        or else Lines.Get_Line (200) /= Expected (200)
        or else Lines.Get_Line (64) /= Expected (64)
        or else not Line_Fails (Lines, 201)
      then
         return Fail (": a line of a long file is wrong");
      end if;

      for N in 60 .. 70 loop
         if Lines.Get_Line (N) /= Expected (N) then
            return Fail (": lines read in order are wrong");
         end if;
      end loop;

      return True;
   end Lines_Are_Right;

   -----------------------
   -- Readers_Are_Right --
   -----------------------

   function Readers_Are_Right
     (Archive : in out Rose.Interfaces.Archives.Zip_Archive.Client
        .Zip_Archive_Client)
      return Boolean
   is
      function Expected (Offset : Natural) return Stream_Element
      is (Stream_Element ((Offset / 4096) mod 256));

      Hello        : Rose.Interfaces.Streams.Readable.Readable_Object'Class :=
        Archive.Get_Leaf (2);
      Pattern_File : File_Class := Archive.Get_Ordinary_File (5);
      Buffer       : Stream_Element_Array (1 .. 64);
      Last         : Stream_Element_Offset;
   begin
      declare
         Opened : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := Hello.Open_Reader;
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Text   : constant String := "hello, world" & Character'Val (10);
      begin
         Reader.Open (Opened.Releasable_Reader_Cap);
         Reader.Read (Buffer, Last);
         if Last /= Text'Length
           or else (for some I in Text'Range =>
                      Buffer (Stream_Element_Offset (I))
                        /= Character'Pos (Text (I)))
         then
            return Fail (": a stored file reads wrong");
         end if;
         Reader.Read (Buffer, Last);
         if Last >= Buffer'First then
            return Fail (": a stored file reads past its end");
         end if;
         Reader.Release;
      end;

      declare
         Opened : Rose.Interfaces.Streams.Seekable_Reader
           .Seekable_Reader_Object'Class :=
             Pattern_File.Open_Seekable_Reader;
         Reader : Rose.Interfaces.Streams.Seekable_Reader.Client
           .Seekable_Reader_Client;

         function Reads_At (Offset : Natural) return Boolean;
         --  Seek to Offset, and read four bytes of the pattern.

         --------------
         -- Reads_At --
         --------------

         function Reads_At (Offset : Natural) return Boolean is
         begin
            Reader.Seek (Rose.Words.Word_64 (Offset));
            Reader.Read (Buffer (1 .. 4), Last);
            return Last = 4
              and then (for all I in 0 .. 3 =>
                          Buffer (Stream_Element_Offset (I + 1))
                            = Expected (Offset + I));
         end Reads_At;

      begin
         Reader.Open (Opened.Seekable_Reader_Cap);

         --  Beyond the restart interval, back before it, and forward
         --  again within it.

         if not Reads_At (4096 * 500 - 2)
           or else not Reads_At (4096 * 3 - 2)
           or else not Reads_At (4096 * 200 - 1)
           or else not Reads_At (Pattern_Size - 4)
         then
            return Fail (": a seek in a deflated file reads wrong");
         end if;

         Reader.Seek (10_000_000);
         Reader.Read (Buffer, Last);
         if Last >= Buffer'First then
            return Fail (": a seek past the end reads");
         end if;
         Reader.Release;
      end;

      return True;
   end Readers_Are_Right;

   -----------------
   -- Retype_Test --
   -----------------

   function Retype_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Retype test");

      --  A file's state names the cap set service its new process uses:
      --  without one, no kind can start from it.

      if Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no cap set server)");
         Test_Bank.Destroy;
         return True;
      end if;

      Result := Run_Retype (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Retype_Test;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Kinds : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank);
      Top   : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;
   begin
      if Kinds = Rose.Capabilities.Null_Capability then
         return Fail (": no kinds server");
      end if;

      Top.Open (Tests.Registry.Launch_Directory (Bank, Kinds));
      if Top.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         return Fail (": no directory");
      end if;

      declare
         File     : Writable_File_Class :=
           Top.Create_File_Of_Kind ("archive.zip", Tests.Registry.Zip_Kind);
         Archive  : Rose.Interfaces.Archives.Zip_Archive.Client
           .Zip_Archive_Client;
         Old_Docs : Directory.Client.Directory_Client;
      begin
         if File.Writable_File_Cap = Rose.Capabilities.Null_Capability
           or else Top.Entry_Kind (1) /= Tests.Registry.Zip_Kind
         then
            return Fail (": no zip file");
         end if;

         Archive.Open (File.File_Cap);

         --  An empty file isn't an archive.

         if not Tree_Fails (Archive) or else Archive.Size /= 0 then
            return Fail (": an empty file has a tree");
         end if;

         --  The archive's root.

         Write_Archive (File, Tests.Zip_Data.Good);
         if Archive.Size /= Tests.Zip_Data.Good'Length
           or else Archive.Entry_Count /= 5
           or else Archive.Entry_Name (1) /= "docs"
           or else Archive.Entry_Name (2) /= "hello.txt"
           or else Archive.Entry_Name (3) /= "lines.txt"
           or else Archive.Entry_Name (4) /= "packed.txt"
           or else Archive.Entry_Name (5) /= "pattern.bin"
           or else Archive.Entry_Name (6) /= ""
           or else Archive.Find_Entry ("pattern.bin") /= 5
           or else Archive.Find_Entry ("nothing") /= 0
         then
            return Fail (": the root's entries are wrong");
         end if;

         if Archive.Entry_Kind_Of (1) /= Tree.Branch
           or else Archive.Entry_Kind_Of (2) /= Tree.Leaf
           or else Archive.Entry_Kind_Of (6) /= Tree.Other
           or else Archive.Entry_File_Kind (1) /= Directory.Directory
           or else Archive.Entry_File_Kind (2) /= Directory.Ordinary_File
           or else Archive.Entry_Kind (2)
             /= Rose.Interfaces.Text.Lines.Lines_Interface
           or else Archive.Entry_Size (1) /= 0
           or else Archive.Entry_Size (2) /= 13
           or else Archive.Entry_Size (4) /= 7
           or else Archive.Entry_Size (5) /= Pattern_Size
           or else Archive.Entry_Modified (2) /= Hello_Modified
         then
            return Fail (": the root's entries' kinds, sizes or times");
         end if;

         begin
            declare
               Kind : constant Rose.Objects.Endpoint_Id :=
                 Archive.Entry_Kind (1);
               pragma Unreferenced (Kind);
            begin
               return Fail (": a directory has a kind of file");
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         begin
            declare
               Special : Rose.Interfaces.Streams.Reader.Reader_Object'Class
                 := Archive.Get_Special_Reader (2);
               pragma Unreferenced (Special);
            begin
               return Fail (": an archive has a special file");
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  Directories, with an entry of their own and without.

         declare
            Docs : Directory_Class := Archive.Get_Directory (1);
         begin
            if Docs.Entry_Count /= 2
              or else Docs.Entry_Name (1) /= "notes"
              or else Docs.Entry_Name (2) /= "readme.txt"
              or else Docs.Entry_Kind_Of (1) /= Tree.Branch
            then
               return Fail (": a directory's entries are wrong");
            end if;

            declare
               Notes : Directory_Class := Docs.Get_Directory (1);
            begin
               if Notes.Entry_Count /= 1
                 or else Notes.Entry_Name (1) /= "deep.txt"
                 or else Notes.Entry_Size (1) /= 5
               then
                  return Fail (": a directory with no entry is wrong");
               end if;
            end;

            Old_Docs.Open (Docs.Directory_Cap);
         end;

         if not Lines_Are_Right (Archive)
           or else not Readers_Are_Right (Archive)
         then
            return False;
         end if;

         --  A file that can't be read is listed, with its size.

         declare
            Packed : File_Class := Archive.Get_Ordinary_File (4);
         begin
            if Packed.Size /= 7 then
               return Fail (": a bzip2 file's size is wrong");
            end if;

            declare
               Opened : Rose.Interfaces.Streams.Releasable_Reader
                 .Releasable_Reader_Object'Class := Packed.Open_Reader;
               pragma Unreferenced (Opened);
            begin
               return Fail (": a bzip2 file was read");
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  A version is bytes only.

         declare
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                File.New_Version;
            Version     : Rose.Interfaces.Files.Transactional_Writable_File
              .Client.Transactional_Writable_File_Client;
         begin
            Version.Open (New_Version.Transactional_Writable_File_Cap);
            if Version.Size /= Tests.Zip_Data.Good'Length then
               return Fail (": a version's bytes are wrong");
            end if;
            Version.Release;
         end;

         --  Bytes that aren't an archive: the tree fails, and the bytes
         --  work.

         Write_Archive (File, Tests.Zip_Data.Bad);
         if not Tree_Fails (Archive)
           or else Archive.Size /= Tests.Zip_Data.Bad'Length
         then
            return Fail (": a refused archive has a tree");
         end if;

         --  The archive again: the tree is back, and what was given out
         --  from the old one fails.

         Write_Archive (File, Tests.Zip_Data.Good);
         if Archive.Entry_Count /= 5 then
            return Fail (": a rewritten archive has no tree");
         end if;

         if not Tree_Fails (Old_Docs) then
            return Fail (": a directory of an old tree works");
         end if;

         declare
            Docs : Directory_Class := Archive.Get_Directory (1);
         begin
            if Docs.Entry_Count /= 2 then
               return Fail (": a directory of a new tree is wrong");
            end if;
         end;
      end;

      return True;
   end Run;

   ----------------
   -- Run_Retype --
   ----------------

   function Run_Retype (Bank : Rose.Capabilities.Capability) return Boolean
   is
      Text_Kind : constant Rose.Objects.Endpoint_Id :=
        Rose.Interfaces.Text.Lines.Lines_Interface;
      Kinds     : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank);
      Top       : Rose.Interfaces.Files.Rekinding_Directory.Client
        .Rekinding_Directory_Client;
   begin
      if Kinds = Rose.Capabilities.Null_Capability then
         return Fail (": no kinds server");
      end if;

      Top.Open (Tests.Registry.Launch_Directory (Bank, Kinds));
      if Top.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         return Fail (": no directory");
      end if;

      declare
         File     : Writable_File_Class := Top.Create_File ("archive.zip");
         Old      : Rose.Interfaces.Files.File.Client.File_Client;
         Created  : Rose.Interfaces.Core.Units.Time;
         Modified : Rose.Interfaces.Core.Units.Time;
         Archive  : Rose.Interfaces.Archives.Zip_Archive.Client
           .Zip_Archive_Client;
      begin

         --  A zip archive's bytes in an ordinary file, which is text, with
         --  a version open: a version of a file whose kind changes is
         --  dropped, and can't stop the new one making its own.

         Write_Archive (File, Tests.Zip_Data.Good);
         Old.Open (File.File_Cap);
         Created := Old.Created;
         Modified := Old.Modified;
         if Top.Entry_Kind (1) /= Text_Kind then
            return Fail (": a new file isn't text");
         end if;

         declare
            Pending : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class := File.New_Version;
            pragma Unreferenced (Pending);
         begin
            if Change_Fails (Top, "archive.zip", Tests.Registry.Zip_Kind) then
               return Fail (": a text file couldn't be made a zip archive");
            end if;
         end;

         --  The file is now an archive, from the same bytes and times, and
         --  the caps to the old file fail.

         if Top.Entry_Kind (1) /= Tests.Registry.Zip_Kind then
            return Fail (": the kind didn't change");
         end if;

         begin
            declare
               Size : constant System.Storage_Elements.Storage_Count :=
                 Old.Size;
               pragma Unreferenced (Size);
            begin
               return Fail (": the old file still works");
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         declare
            Changed : File_Class := Top.Get_Ordinary_File (1);
         begin
            Archive.Open (Changed.File_Cap);
            if Archive.Entry_Count /= 5
              or else Changed.Size /= Tests.Zip_Data.Good'Length
            then
               return Fail (": the changed file isn't the archive");
            elsif Changed.Created /= Created
              or else Changed.Modified /= Modified
            then
               return Fail (": the changed file's times are wrong");
            end if;
         end;

         declare
            Writable    : Writable_File_Class := Top.Get_Writable_File (1);
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                Writable.New_Version;
            Version     : Rose.Interfaces.Files.Transactional_Writable_File
              .Client.Transactional_Writable_File_Client;
         begin
            Version.Open (New_Version.Transactional_Writable_File_Cap);
            if Version.Size /= Tests.Zip_Data.Good'Length then
               return Fail (": the changed file's version is wrong");
            end if;
            Version.Release;
         end;

         --  What can't change fails, and changes nothing: a name that
         --  isn't an entry, a directory, and a kind the table doesn't
         --  have. The file's own kind changes nothing either.

         declare
            Sub : Rose.Interfaces.Files.Writable_Directory
              .Writable_Directory_Object'Class :=
                Top.Create_Directory ("sub");
            pragma Unreferenced (Sub);
         begin
            null;
         end;

         if not Change_Fails (Top, "missing", Tests.Registry.Zip_Kind)
           or else not Change_Fails (Top, "sub", Tests.Registry.Zip_Kind)
           or else not Change_Fails
             (Top, "archive.zip", 16#0123_4567_89AB_CDEF#)
         then
            return Fail (": a change that can't be made was made");
         end if;

         if Change_Fails (Top, "archive.zip", Tests.Registry.Zip_Kind) then
            return Fail (": a change to the file's own kind failed");
         elsif Top.Entry_Kind (1) /= Tests.Registry.Zip_Kind
           or else Archive.Entry_Count /= 5
         then
            return Fail (": a change that wasn't made changed the file");
         end if;

         --  Back to text: the tree's caps fail, and the bytes are the
         --  archive's.

         if Change_Fails (Top, "archive.zip", Text_Kind) then
            return Fail (": a zip archive couldn't be made text");
         elsif Top.Entry_Kind (1) /= Text_Kind then
            return Fail (": the kind didn't change back");
         elsif not Tree_Fails (Archive) then
            return Fail (": the tree works after the change back");
         end if;

         declare
            Text_File : File_Class := Top.Get_Ordinary_File (1);
         begin
            if Text_File.Size /= Tests.Zip_Data.Good'Length
              or else Text_File.Modified /= Modified
              or else not Starts_As_Archive (Text_File)
            then
               return Fail (": the bytes didn't come back");
            end if;
         end;
      end;

      return True;
   end Run_Retype;

   --------------
   -- Run_View --
   --------------

   function Run_View
     (Bank      : Rose.Capabilities.Capability;
      View_Bank : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class)
      return Boolean
   is
      Text_Kind : constant Rose.Objects.Endpoint_Id :=
        Rose.Interfaces.Text.Lines.Lines_Interface;
      Kinds     : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank, Viewing => True);
      Table     : Rose.Interfaces.Files.Viewing_Kind_Table.Client
        .Viewing_Kind_Table_Client;
      Top       : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;
   begin
      if Kinds = Rose.Capabilities.Null_Capability then
         return Fail (": no kinds server");
      end if;

      Table.Open (Kinds);

      begin
         declare
            Viewer : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
              Table.View_For (Tests.Registry.Test_Kind);
            pragma Unreferenced (Viewer);
         begin
            return Fail (": a kind with no viewer has one");
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      Top.Open (Tests.Registry.Launch_Directory (Bank, Table.Kind_Table_Cap));
      if Top.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         return Fail (": no directory");
      end if;

      declare
         File     : Writable_File_Class := Top.Create_File ("archive.zip");
         Viewer   : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Table.View_For (Tests.Registry.Zip_Kind);
         Endpoint : Rose.Capabilities.Capability;
         View     : Rose.Capabilities.Capability;
         Archive  : Rose.Interfaces.Archives.Zip_Archive.Client
           .Zip_Archive_Client;
         Old_Docs : Directory.Client.Directory_Client;
      begin
         Write_Archive (File, Tests.Zip_Data.Good);

         --  The asker launches the viewer against a bank of its own.

         Endpoint := Viewer.Launch_Command (View_Bank.Bank_Cap);
         if Endpoint = Rose.Capabilities.Null_Capability then
            return Fail (": the viewer didn't launch");
         end if;

         Rose.Core.Zip_View_Client.Call
           (Endpoint        => Endpoint,
            Create_Endpoint => Tests.Registry.Create_Endpoint,
            Source          => File.File_Cap,
            Archive         => View);
         Archive.Open (View);

         --  The view is the archive, with the file's size, times and
         --  bytes.

         if Archive.Entry_Count /= 5
           or else Archive.Entry_Name (1) /= "docs"
           or else Archive.Entry_Name (5) /= "pattern.bin"
           or else Archive.Find_Entry ("hello.txt") /= 2
           or else Archive.Entry_Kind (2) /= Text_Kind
           or else Archive.Entry_Size (5) /= Pattern_Size
           or else Archive.Entry_Modified (2) /= Hello_Modified
         then
            return Fail (": the view's entries are wrong");
         end if;

         if Archive.Size /= Tests.Zip_Data.Good'Length
           or else Archive.Size /= File.Size
           or else Archive.Created /= File.Created
           or else Archive.Modified /= File.Modified
           or else not Starts_As_Archive (Archive)
         then
            return Fail (": the view's bytes or times aren't the file's");
         end if;

         declare
            Docs : Directory_Class := Archive.Get_Directory (1);
         begin
            if Docs.Entry_Count /= 2
              or else Docs.Entry_Name (2) /= "readme.txt"
            then
               return Fail (": a directory of the view is wrong");
            end if;
            Old_Docs.Open (Docs.Directory_Cap);
         end;

         if not Lines_Are_Right (Archive)
           or else not Readers_Are_Right (Archive)
         then
            return False;
         end if;

         --  The view follows the file's bytes.

         Write_Archive (File, Tests.Zip_Data.Bad);
         if not Tree_Fails (Archive)
           or else Archive.Size /= Tests.Zip_Data.Bad'Length
         then
            return Fail (": a view of bytes that aren't an archive works");
         end if;

         Write_Archive (File, Tests.Zip_Data.Good);
         if Archive.Entry_Count /= 5 then
            return Fail (": a view of a rewritten archive has no tree");
         end if;

         if not Tree_Fails (Old_Docs) then
            return Fail (": a directory of an old view's tree works");
         end if;

         --  Destroying the bank ends the view, and leaves the file.

         View_Bank.Destroy;

         if not Tree_Fails (Archive) then
            return Fail (": a view works after its bank is destroyed");
         end if;

         if Top.Entry_Kind (1) /= Text_Kind
           or else File.Size /= Tests.Zip_Data.Good'Length
         then
            return Fail (": the viewed file changed");
         end if;
      end;

      return True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Fail (": a call failed");
   end Run_View;

   -----------------------
   -- Starts_As_Archive --
   -----------------------

   function Starts_As_Archive (File : in out File_Class) return Boolean is
      Opened : Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class := File.Open_Reader;
      Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
        .Releasable_Reader_Client;
      Buffer : Stream_Element_Array (1 .. 4);
      Last   : Stream_Element_Offset;
   begin
      Reader.Open (Opened.Releasable_Reader_Cap);
      Reader.Read (Buffer, Last);
      Reader.Release;
      return Last = 4 and then Buffer = (16#50#, 16#4B#, 16#03#, 16#04#);
   end Starts_As_Archive;

   ----------------
   -- Tree_Fails --
   ----------------

   function Tree_Fails (Item : in out Tree.Tree_Object'Class) return Boolean
   is
   begin
      declare
         Count : constant Natural := Item.Entry_Count;
         pragma Unreferenced (Count);
      begin
         return False;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Tree_Fails;

   ---------------
   -- View_Test --
   ---------------

   --  The view's bank is destroyed by the test, as its asker's would be,
   --  and here too if the test failed first.

   function View_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      View_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("View test");
      Result := Run_View (Test_Bank.Bank_Cap, View_Bank);
      if not Result then
         begin
            View_Bank.Destroy;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end if;
      Test_Bank.Destroy;
      return Result;
   end View_Test;

   -------------------
   -- Write_Archive --
   -------------------

   procedure Write_Archive
     (File : in out Writable_File_Class;
      Data : Stream_Element_Array)
   is
      Piece : constant Stream_Element_Offset := 1024;
      First : Stream_Element_Offset := Data'First;
   begin
      Tests.Files.Rewrite
        (File,
         Data (First .. Stream_Element_Offset'Min (Data'Last,
                                                   First + Piece - 1)));
      First := First + Piece;
      while First <= Data'Last loop
         Tests.Files.Append
           (File,
            Data (First .. Stream_Element_Offset'Min (Data'Last,
                                                      First + Piece - 1)));
         First := First + Piece;
      end loop;
   end Write_Archive;

   --------------
   -- Zip_Test --
   --------------

   function Zip_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Zip test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Zip_Test;

end Tests.Zip;
