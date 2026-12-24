--  dcf_extract [--memory] ARCHIVE DIRECTORY
--
--  Unpack every entry of the zip file ARCHIVE into DIRECTORY with DCF-Ada,
--  checking each entry's CRC-32, for scripts/test-dcf (#1932). With
--  --memory, the archive is read into memory first, and DCF-Ada reads it
--  through an Array_Zipstream (#2173), not a File_Zipstream. An entry
--  whose name ends in / is made as a directory. An entry that DCF-Ada
--  lists but can't extract, such as one compressed with bzip2, isn't
--  written: extracting it must raise Unsupported_Entry, and its message is
--  written to standard output as "UNSUPPORTED message". On any other
--  failure, write the exception's name and message to standard error and
--  exit with 1; with the wrong arguments, exit with 2.

with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with DCF.Streams;
with DCF.Unzip.Streams;
with DCF.Zip;

procedure DCF_Extract is

   use Ada.Command_Line;

   --  A stream that discards what is written to it, for the entries that
   --  must fail to extract.

   type Discard_Stream is new Ada.Streams.Root_Stream_Type with null record;

   overriding procedure Read
     (Stream : in out Discard_Stream;
      Item   :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Discard_Stream;
      Item   :        Ada.Streams.Stream_Element_Array) is null;

   procedure Extract_Archive
     (Archive : in out DCF.Streams.Root_Zipstream_Type'Class;
      Directory : String);
   --  Unpack every entry of Archive into Directory.

   procedure Extract_File (Archive_Name, Directory : String);
   --  Unpack the archive in the file Archive_Name, read as a file.

   procedure Extract_In_Memory (Archive_Name, Directory : String);
   --  Unpack the archive in the file Archive_Name, read into memory.

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Discard_Stream;
      Item   :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
   begin
      Last := Item'First - 1;
      raise Program_Error with "Discard_Stream can't be read";
   end Read;

   ---------------------
   -- Extract_Archive --
   ---------------------

   procedure Extract_Archive
     (Archive : in out DCF.Streams.Root_Zipstream_Type'Class;
      Directory : String)
   is
      Info : DCF.Zip.Zip_Info;

      procedure Extract_Entry (File : DCF.Zip.Archived_File);

      -------------------
      -- Extract_Entry --
      -------------------

      procedure Extract_Entry (File : DCF.Zip.Archived_File) is
         Name : constant String := File.Name;
         Path : constant String := Directory & "/" & Name;
      begin
         if not File.Readable then
            declare
               Discard : Discard_Stream;
            begin
               DCF.Unzip.Streams.Extract
                 (Destination      => Discard,
                  Archive_Info     => Info,
                  File             => File,
                  Verify_Integrity => True);
               raise Program_Error with
                 Name & " isn't readable, but extracting it succeeded";
            exception
               when E : DCF.Zip.Unsupported_Entry =>
                  Ada.Text_IO.Put_Line
                    ("UNSUPPORTED " & Ada.Exceptions.Exception_Message (E));
            end;
            return;
         end if;

         if Name'Length > 0 and then Name (Name'Last) = '/' then
            Ada.Directories.Create_Path (Path);
            return;
         end if;

         Ada.Directories.Create_Path
           (Ada.Directories.Containing_Directory (Path));

         declare
            use Ada.Streams.Stream_IO;
            Target : File_Type;
         begin
            Create (Target, Out_File, Path);
            DCF.Unzip.Streams.Extract
              (Destination      => Stream (Target).all,
               Archive_Info     => Info,
               File             => File,
               Verify_Integrity => True);
            Close (Target);
         end;
      end Extract_Entry;

      procedure Extract_All is new DCF.Zip.Traverse (Extract_Entry);

   begin
      DCF.Zip.Load (Info, Archive, Case_Sensitive => True);
      Extract_All (Info);
   end Extract_Archive;

   ------------------
   -- Extract_File --
   ------------------

   procedure Extract_File (Archive_Name, Directory : String) is
      Archive : DCF.Streams.File_Zipstream := DCF.Streams.Open (Archive_Name);
   begin
      Extract_Archive (Archive, Directory);
   end Extract_File;

   -----------------------
   -- Extract_In_Memory --
   -----------------------

   procedure Extract_In_Memory (Archive_Name, Directory : String) is
      use type Ada.Streams.Stream_Element_Offset;
      Size  : constant Ada.Streams.Stream_Element_Offset :=
        Ada.Streams.Stream_Element_Offset
          (Ada.Directories.Size (Archive_Name));
      Bytes : constant not null access Ada.Streams.Stream_Element_Array :=
        new Ada.Streams.Stream_Element_Array (1 .. Size);
      File  : Ada.Streams.Stream_IO.File_Type;
      Last  : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Archive_Name);
      Ada.Streams.Stream_IO.Read (File, Bytes.all, Last);
      Ada.Streams.Stream_IO.Close (File);
      if Last /= Size then
         raise Program_Error with Archive_Name & " ends early";
      end if;

      declare
         Archive : DCF.Streams.Array_Zipstream (Bytes);
      begin
         Extract_Archive (Archive, Directory);
      end;
   end Extract_In_Memory;

begin
   if Argument_Count = 3 and then Argument (1) = "--memory" then
      Extract_In_Memory (Argument (2), Argument (3));
   elsif Argument_Count = 2 then
      Extract_File (Argument (1), Argument (2));
   else
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: dcf_extract [--memory] ARCHIVE DIRECTORY");
      Set_Exit_Status (2);
   end if;

exception
   when E : others =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "dcf_extract: " & Ada.Exceptions.Exception_Name (E)
         & ": " & Ada.Exceptions.Exception_Message (E));
      Set_Exit_Status (Failure);
end DCF_Extract;
