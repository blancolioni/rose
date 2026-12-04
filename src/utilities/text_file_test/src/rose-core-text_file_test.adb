with Ada.IO_Exceptions;
with Ada.Text_IO;

procedure Rose.Core.Text_File_Test
  (Current_Writable_Directory : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Name                       : String;
   Fail_Part_Way              : Boolean := False;
   Leave_Open                 : Boolean := False;
   Check                      : Boolean := False)
is
   pragma Unreferenced (Current_Writable_Directory);
   --  The run-time system opens Name in the current directory itself
   --  (ADR 0045). The command asks for the role so that petal gives it.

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

   if Check then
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

      Put_Line ("text file test passed");
   end if;

end Rose.Core.Text_File_Test;
