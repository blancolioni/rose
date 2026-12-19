with Ada.Exceptions;
with Ada.Integer_Text_IO;
with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Rose.Paths;

procedure Rose.Core.Text_File_Test
  (Current_Writable_Directory : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Named_Directories          : in out
     Rose.Interfaces.Files.Directory_Names.Directory_Names_Object'Class;
   Name                       : String;
   Fail_Part_Way              : Boolean := False;
   Leave_Open                 : Boolean := False;
   Check                      : Boolean := False;
   Named                      : Boolean := False)
is
   pragma Unreferenced (Current_Writable_Directory, Named_Directories);
   --  The run-time system opens Name in the current directory itself
   --  (ADR 0045), and a //name through the Named_Directories role. The
   --  command asks for the roles so that petal gives them.

   use Ada.Text_IO;

   New_Name : constant String := Name & ".new";

   procedure Fail (Message : String);
   --  Report Message and fail the command.

   procedure Expect (File : File_Type; Line : String);
   --  Fail unless the next line of File is Line.

   procedure Expect_End (File : File_Type);
   --  Fail unless File has nothing more to read.

   procedure Check_Contents;
   --  Fail unless Name holds the four lines the plain test leaves.

   procedure Check_Refused (Path : String);
   --  Fail unless opening Path raises Name_Error.

   procedure Check_Delete_Refused;
   --  Fail unless Delete raises Use_Error.

   procedure Check_Number_IO;
   --  Write integers and enumeration values to NAME.num with Integer_IO
   --  and Enumeration_IO, and fail unless Get reads them back (#1425).

   procedure Check_Stream_IO;
   --  Write NAME.bin with Ada.Streams.Stream_IO, add to it, and fail
   --  unless it reads back, sizes and seeks as it should (#1425).

   procedure Check_Named;
   --  Read //system/version, which only the Named_Directories role gives
   --  (#1396), and fail unless creating NAME in //system is refused, as
   --  the role's directories are read-only (ADR 0045, section 3), and a
   --  name that no directory has is refused as such.

   --------------------
   -- Check_Contents --
   --------------------

   procedure Check_Contents is
      File : File_Type;
   begin
      Open (File, In_File, Name);
      Expect (File, "line 1");
      Expect (File, "line 2");
      Expect (File, "line 3");
      Expect (File, "line 4");
      Expect_End (File);
      Close (File);
   end Check_Contents;

   --------------------------
   -- Check_Delete_Refused --
   --------------------------

   procedure Check_Delete_Refused is
      File : File_Type;
   begin
      Open (File, In_File, Name);
      Delete (File);
      Fail ("Delete was not refused");
   exception
      when Ada.IO_Exceptions.Use_Error =>
         null;
   end Check_Delete_Refused;

   -----------------
   -- Check_Named --
   -----------------

   procedure Check_Named is
      File   : File_Type;
      Buffer : String (1 .. 80);
      Last   : Natural;
   begin
      Open (File, In_File, "//system/version");
      if End_Of_File (File) then
         Fail ("//system/version is empty");
      end if;
      Get_Line (File, Buffer, Last);
      Close (File);
      if Last = 0 then
         Fail ("//system/version starts with an empty line");
      end if;
      Put_Line ("named version: " & Buffer (1 .. Last));

      begin
         Create (File, Out_File, "//system/" & Name);
         Close (File);
         Fail ("created //system/" & Name);
      exception
         when Ada.IO_Exceptions.Use_Error =>
            Put_Line ("named create refused");
      end;

      --  Text_IO refuses a name that the server doesn't have, and the
      --  run-time system's walk says why.

      Check_Refused ("//no-such-name/" & Name);

      declare
         Where : Rose.Paths.Location;
      begin
         Rose.Paths.Find ("//no-such-name/" & Name, Where);
         Rose.Paths.Release (Where);
         Fail ("found //no-such-name/" & Name);
      exception
         when E : Ada.IO_Exceptions.Name_Error =>
            Rose.Paths.Release (Where);
            Put_Line ("named unknown: "
                      & Ada.Exceptions.Exception_Message (E));
      end;
   end Check_Named;

   ---------------------
   -- Check_Number_IO --
   ---------------------

   procedure Check_Number_IO is
      type Colour is (Red, Green, Blue);

      package Long_IO is new Integer_IO (Long_Long_Integer);
      package Colour_IO is new Enumeration_IO (Colour);
      package Boolean_IO is new Enumeration_IO (Boolean);

      Num_Name : constant String := Name & ".num";
      File     : File_Type;
      Int      : Integer;
      Long     : Long_Long_Integer;
      Hue      : Colour;
      Flag     : Boolean;
      Image    : String (1 .. 8);
   begin
      Create (File, Out_File, Num_Name);
      Ada.Integer_Text_IO.Put (File, -42);
      New_Line (File);
      Long_IO.Put (File, 12_345_678_901);
      New_Line (File);
      Ada.Integer_Text_IO.Put (File, 255, Width => 0, Base => 16);
      New_Line (File);
      Colour_IO.Put (File, Green);
      Put (File, ' ');
      Boolean_IO.Put (File, True, Set => Lower_Case);
      New_Line (File);
      Close (File);

      Open (File, In_File, Num_Name);
      Ada.Integer_Text_IO.Get (File, Int);
      if Int /= -42 then
         Fail ("Integer_IO read" & Int'Image & ", not -42");
      end if;
      Long_IO.Get (File, Long);
      if Long /= 12_345_678_901 then
         Fail ("Integer_IO read" & Long'Image & ", not 12345678901");
      end if;
      Ada.Integer_Text_IO.Get (File, Int);
      if Int /= 255 then
         Fail ("Integer_IO read" & Int'Image & ", not 16#FF#");
      end if;
      Colour_IO.Get (File, Hue);
      if Hue /= Green then
         Fail ("Enumeration_IO read " & Hue'Image & ", not GREEN");
      end if;
      Boolean_IO.Get (File, Flag);
      if not Flag then
         Fail ("Enumeration_IO read FALSE, not true");
      end if;
      Close (File);

      Ada.Integer_Text_IO.Put (Image, 7);
      if Image /= "       7" then
         Fail ("Integer_IO put '" & Image & "', not 7");
      end if;
      Colour_IO.Put (Image, Blue, Set => Lower_Case);
      if Image /= "blue    " then
         Fail ("Enumeration_IO put '" & Image & "', not blue");
      end if;
   end Check_Number_IO;

   -------------------
   -- Check_Refused --
   -------------------

   procedure Check_Refused (Path : String) is
      File : File_Type;
   begin
      Open (File, In_File, Path);
      Close (File);
      Fail ("opened " & Path);
   exception
      when Ada.IO_Exceptions.Name_Error =>
         null;
   end Check_Refused;

   ---------------------
   -- Check_Stream_IO --
   ---------------------

   procedure Check_Stream_IO is
      package SIO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      use type SIO.Count;

      Bin_Name : constant String := Name & ".bin";
      File     : SIO.File_Type;
      Data     : Stream_Element_Array (1 .. 300);
      Got      : Stream_Element_Array (1 .. 300);
      Last     : Stream_Element_Offset;
      Number   : Integer;

      procedure Expect_Size (Size : SIO.Count; What : String);
      --  Fail unless File's size is Size.

      procedure Expect_Size (Size : SIO.Count; What : String) is
      begin
         if SIO.Size (File) /= Size then
            Fail (What & " size" & SIO.Size (File)'Image
                  & ", not" & Size'Image);
         end if;
      end Expect_Size;

   begin
      for I in Data'Range loop
         Data (I) := Stream_Element (I mod 256);
      end loop;

      --  Written, then added to.

      SIO.Create (File, SIO.Out_File, Bin_Name);
      SIO.Write (File, Data (1 .. 200));
      Integer'Write (SIO.Stream (File), 1425);
      Expect_Size (204, "written");
      SIO.Close (File);

      SIO.Open (File, SIO.Append_File, Bin_Name);
      if SIO.Index (File) /= 205 then
         Fail ("appending at" & SIO.Index (File)'Image & ", not 205");
      end if;
      SIO.Write (File, Data (201 .. 300));
      SIO.Close (File);

      --  Read back in order, to its end.

      SIO.Open (File, SIO.In_File, Bin_Name);
      Expect_Size (304, "read");
      SIO.Read (File, Got (1 .. 200), Last);
      Integer'Read (SIO.Stream (File), Number);
      SIO.Read (File, Got (201 .. 300), Last);
      if Last /= 300 or else Got /= Data or else Number /= 1425 then
         Fail ("Stream_IO read back something else");
      end if;
      if not SIO.End_Of_File (File) then
         Fail ("Stream_IO is not at the end");
      end if;

      --  Back, forward, and past the end.

      SIO.Set_Index (File, 101);
      SIO.Read (File, Got (1 .. 10), Last);
      if Last /= 10 or else Got (1 .. 10) /= Data (101 .. 110) then
         Fail ("Stream_IO read the wrong part after Set_Index");
      end if;
      SIO.Read (File, Got (1 .. 1), Last, From => 3);
      if Last /= 1 or else Got (1) /= Data (3) then
         Fail ("Stream_IO read the wrong part with From");
      end if;
      SIO.Read (File, Got (1 .. 2), Last, From => 300);
      if Last /= 2 or else Got (1 .. 2) /= Data (296 .. 297) then
         Fail ("Stream_IO read the wrong part going forward");
      end if;
      SIO.Set_Index (File, 400);
      SIO.Read (File, Got (1 .. 1), Last);
      if Last /= 0 or else not SIO.End_Of_File (File) then
         Fail ("Stream_IO read past its end");
      end if;
      SIO.Close (File);

      --  A file being written can't go back, and a file that is opened to
      --  be written from its start can't be written over.

      SIO.Open (File, SIO.Out_File, Bin_Name);
      begin
         SIO.Write (File, Data (1 .. 10));
         Fail ("Stream_IO wrote over a file opened to be written");
      exception
         when SIO.Use_Error =>
            null;
      end;
      SIO.Close (File);

      SIO.Create (File, SIO.Out_File, Bin_Name);
      SIO.Write (File, Data (1 .. 10));
      begin
         SIO.Write (File, Data (1 .. 1), To => 1);
         Fail ("Stream_IO wrote over what it had written");
      exception
         when SIO.Use_Error =>
            null;
      end;
      SIO.Close (File);

      SIO.Open (File, SIO.In_File, Bin_Name);
      Expect_Size (10, "rewritten");

      --  Delete is refused, as Text_IO's is, and so is a temporary file:
      --  there is nowhere to make one.

      begin
         SIO.Delete (File);
         Fail ("Stream_IO Delete was not refused");
      exception
         when SIO.Use_Error =>
            null;
      end;

      begin
         SIO.Create (File);
         SIO.Close (File);
         Fail ("Stream_IO made a temporary file");
      exception
         when SIO.Use_Error =>
            null;
      end;
   end Check_Stream_IO;

   ------------
   -- Expect --
   ------------

   procedure Expect (File : File_Type; Line : String) is
      Buffer : String (1 .. 80);
      Last   : Natural;
   begin
      if End_Of_File (File) then
         Fail ("expected '" & Line & "' but reached the end");
      end if;
      Get_Line (File, Buffer, Last);
      if Buffer (1 .. Last) /= Line then
         Fail ("expected '" & Line & "' but read '"
               & Buffer (1 .. Last) & "'");
      end if;
   end Expect;

   ----------------
   -- Expect_End --
   ----------------

   procedure Expect_End (File : File_Type) is
   begin
      if not End_Of_File (File) then
         Fail ("expected the end of the file");
      end if;
   end Expect_End;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Put_Line ("text file test failed: " & Message);
      raise Program_Error with Message;
   end Fail;

   File : File_Type;

begin

   if Named then
      Check_Named;
      Put_Line ("text file names passed");

   elsif Check then
      Check_Contents;
      Open (File, In_File, New_Name);
      Expect_End (File);
      Close (File);
      Put_Line ("text file check passed");

   elsif Fail_Part_Way then
      declare
         Other : File_Type;
      begin
         Open (File, Out_File, Name);
         Put_Line (File, "half written");
         Create (Other, Out_File, New_Name);
         Put_Line (Other, "half written");
         Put_Line ("text file test failing part way");
         raise Program_Error with "failing part way, as asked";
      end;

   elsif Leave_Open then
      Open (File, Out_File, Name);
      Put_Line (File, "left open");
      Put_Line ("text file test leaving the file open");

   else
      Create (File, Out_File, Name);
      Put_Line (File, "line 1");
      Put_Line (File, "line 2");
      Put_Line (File, "line 3");
      Close (File);

      Open (File, Append_File, Name);
      Put_Line (File, "line 4");
      Close (File);

      Check_Contents;

      Open (File, In_File, Name);
      Expect (File, "line 1");
      Reset (File);
      Expect (File, "line 1");
      Close (File);

      Check_Refused ("/" & Name);
      Check_Refused ("../" & Name);
      Check_Refused ("//nosuch/" & Name);
      Check_Refused (Name & "//x");
      Check_Refused ("x:" & Name);
      Check_Refused (Name & ".missing");

      Check_Delete_Refused;
      Check_Contents;

      Check_Number_IO;
      Check_Stream_IO;

      Put_Line ("text file test passed");
   end if;

end Rose.Core.Text_File_Test;
