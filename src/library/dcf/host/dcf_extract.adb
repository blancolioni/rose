--  dcf_extract ARCHIVE DIRECTORY
--
--  Unpack every entry of the zip file ARCHIVE into DIRECTORY with DCF-Ada,
--  checking each entry's CRC-32, for scripts/test-dcf (#1932). An entry
--  whose name ends in / is made as a directory. On any failure, write the
--  exception's name and message to standard error and exit with 1; with
--  the wrong arguments, exit with 2.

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

   procedure Extract_Archive (Archive_Name, Directory : String);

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
