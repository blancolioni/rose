--  dcf_seek ARCHIVE ENTRY INTERVAL SCRIPT OUTPUT
--
--  Run SCRIPT against the entry ENTRY of the zip file ARCHIVE with a
--  DCF.Unzip.Entry_Readers.Entry_Reader whose restart interval is INTERVAL
--  bytes, for scripts/test-dcf (#1932). Each line of SCRIPT is one of
--
--    seek N   seek to offset N, and write "seek N inflated M points P" to
--             standard output: M is how many bytes the seek inflated on its
--             way, and P how many restart points the reader has
--    read N   read up to N bytes, and append them to OUTPUT
--    all N    read to the end of the entry in pieces of N bytes, appending
--             them to OUTPUT
--
--  At the end, write "points P" to standard output. On any failure, write
--  the exception's name and message to standard error and exit with 1;
--  with the wrong arguments, exit with 2.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with DCF.Streams;
with DCF.Unzip.Entry_Readers;
with DCF.Zip;

procedure DCF_Seek is

   use Ada.Command_Line;
   use Ada.Streams;
   use type DCF.Streams.Zs_Size_Type;

   procedure Run (Archive_Name, Entry_Name, Script_Name, Output_Name : String;
                  Interval : Stream_Element_Count);

   ---------
   -- Run --
   ---------

   procedure Run (Archive_Name, Entry_Name, Script_Name, Output_Name : String;
                  Interval : Stream_Element_Count)
   is
      Archive : aliased DCF.Streams.File_Zipstream :=
                  DCF.Streams.Open (Archive_Name);
      Info    : DCF.Zip.Zip_Info;
      Reader  : DCF.Unzip.Entry_Readers.Entry_Reader;
      Found   : Boolean := False;
      Script  : Ada.Text_IO.File_Type;
      Output  : Stream_IO.File_Type;

      procedure Open_Entry (File : DCF.Zip.Archived_File);

      procedure Read_Into_Output (Count : Stream_Element_Count; Last : out Stream_Element_Offset);

      ----------------
      -- Open_Entry --
      ----------------

      procedure Open_Entry (File : DCF.Zip.Archived_File) is
      begin
         Reader.Open (Info, File, Interval);
         Found := True;
      end Open_Entry;

      procedure Find is new DCF.Zip.Traverse_One_File (Open_Entry);

      ----------------------
      -- Read_Into_Output --
      ----------------------

      procedure Read_Into_Output (Count : Stream_Element_Count; Last : out Stream_Element_Offset) is
         Buffer : Stream_Element_Array (1 .. Count);
      begin
         Reader.Read (Buffer, Last);
         Stream_IO.Write (Output, Buffer (1 .. Last));
      end Read_Into_Output;

   begin
      DCF.Zip.Load (Info, Archive, Case_Sensitive => True);
      Find (Info, Entry_Name);
      if not Found then
         raise Program_Error with "no entry " & Entry_Name;
      end if;

      Ada.Text_IO.Open (Script, Ada.Text_IO.In_File, Script_Name);
      Stream_IO.Create (Output, Stream_IO.Out_File, Output_Name);

      while not Ada.Text_IO.End_Of_File (Script) loop
         declare
            Line  : constant String := Ada.Text_IO.Get_Line (Script);
            Space : constant Natural := Ada.Strings.Fixed.Index (Line, " ");
            Word  : constant String := Line (Line'First .. Space - 1);
            N     : constant DCF.Streams.Zs_Size_Type :=
                      DCF.Streams.Zs_Size_Type'Value (Line (Space + 1 .. Line'Last));
            Last  : Stream_Element_Offset;
         begin
            if Word = "seek" then
               Reader.Seek (N);
               Ada.Text_IO.Put_Line
                 ("seek" & N'Image
                  & " inflated" & Reader.Last_Seek_Inflated'Image
                  & " points" & Reader.Restart_Points'Image);
            elsif Word = "read" then
               Read_Into_Output (Stream_Element_Count (N), Last);
            elsif Word = "all" then
               loop
                  Read_Into_Output (Stream_Element_Count (N), Last);
                  exit when Last < 1;
               end loop;
            else
               raise Program_Error with "bad script line: " & Line;
            end if;
         end;
      end loop;

      Ada.Text_IO.Close (Script);
      Stream_IO.Close (Output);
      Ada.Text_IO.Put_Line ("points" & Reader.Restart_Points'Image);
   end Run;

begin
   if Argument_Count /= 5 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: dcf_seek ARCHIVE ENTRY INTERVAL SCRIPT OUTPUT");
      Set_Exit_Status (2);
      return;
   end if;

   Run (Archive_Name => Argument (1),
        Entry_Name   => Argument (2),
        Script_Name  => Argument (4),
        Output_Name  => Argument (5),
        Interval     => Stream_Element_Count'Value (Argument (3)));

exception
   when E : others =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "dcf_seek: " & Ada.Exceptions.Exception_Name (E)
         & ": " & Ada.Exceptions.Exception_Message (E));
      Set_Exit_Status (Failure);
end DCF_Seek;
