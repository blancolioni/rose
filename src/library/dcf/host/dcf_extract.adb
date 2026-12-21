--  dcf_extract ARCHIVE DIRECTORY
--
--  Unpack every entry of the zip file ARCHIVE into DIRECTORY with DCF-Ada,
--  checking each entry's CRC-32, for scripts/test-dcf (#1932). An entry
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

   procedure Extract_Archive (Archive_Name, Directory : String);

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

   procedure Extract_Archive (Archive_Name, Directory : String) is

      Archive : aliased DCF.Streams.File_Zipstream :=
                  DCF.Streams.Open (Archive_Name);
      Info    : DCF.Zip.Zip_Info;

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

begin
   if Argument_Count /= 2 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: dcf_extract ARCHIVE DIRECTORY");
      Set_Exit_Status (2);
      return;
   end if;

   Extract_Archive (Argument (1), Argument (2));

exception
   when E : others =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "dcf_extract: " & Ada.Exceptions.Exception_Name (E)
         & ": " & Ada.Exceptions.Exception_Message (E));
      Set_Exit_Status (Failure);
end DCF_Extract;
