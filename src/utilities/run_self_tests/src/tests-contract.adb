with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Core.Count_File_Client;
with Rose.Core.Zip_View_Client;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive.Client;
with Rose.Interfaces.Counted_File.Client;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Viewing_Kind_Table.Client;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;

with Tests.Registry;
with Tree_Contract;

package body Tests.Contract is

   use Ada.Streams;
   use Tree_Contract;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_64;

   package Directory renames Rose.Interfaces.Files.Directory;
   package Writers renames Rose.Interfaces.Streams.Releasable_Writer.Client;

   subtype Writable_Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;

   Library_Archive : constant String :=
     "//library/rose-core-tests/contract.zip";
   --  The tree, as scripts/make-contract-zip writes it.

   Piece_Size : constant := 1024;
   --  The bytes of each write, which carries no more than the invocation
   --  buffer.

   Block_Size : constant := 8_192;
   --  The viewer reads its source in blocks of Block_Size bytes.

   Seek_Bound : constant := Restart_Interval + Read_Size + 3 * Block_Size;
   --  The most bytes of the archive that a seek in noise.bin and a read
   --  after it may take, once the file has been read to its end: from a
   --  restart point to the end of the read, which noise.bin's bytes,
   --  which hardly compress, make about as long in the archive as it is
   --  inflated, in whole blocks, with one block more for the entry's
   --  header. The seeks that Cost_Is_Bounded makes are at least twice as
   --  far into the file, so inflating from its start would take at least
   --  twice as much, and up to four times.

   function Run
     (Bank      : Rose.Capabilities.Capability;
      View_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  The test, with its processes in Bank, apart from the view's, which
   --  are in View_Bank.

   procedure Build_Tree (Top : in out Writable_Directory_Class);
   --  Make the tree in Top, its entries in the order that a directory
   --  lists them, by the bytes of their names.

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
