with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Z_Machine.Execution;
with Z_Machine.IO;

procedure Test_Aragain is

   --  Run a story on the host with a script of commands, writing what it
   --  prints to standard output (#1287):
   --
   --     test_aragain STORY COMMANDS [SEED]
   --
   --  "make test-aragain" compares the output with a transcript. The
   --  status line is written as a line of its own, in brackets, each
   --  time the story shows it, and each command is written after the
   --  prompt, as a player would see it.

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Offset;
   use type Z_Machine.Address;

   type Text_Screen is limited new Z_Machine.IO.Screen with record
      Commands : Ada.Text_IO.File_Type;
      Line     : Unbounded_String;
   end record;
   --  Line is what has been written since the last new line, which is
   --  held so that a status line can go above it.

   overriding procedure Put_Character
     (Item : in out Text_Screen;
      Code : Z_Machine.ZSCII);

   overriding procedure Show_Status
     (Item     : in out Text_Screen;
      Location : String;
      Kind     : Z_Machine.IO.Status_Kind;
      First    : Integer;
      Second   : Integer);

   overriding procedure Split_Window
     (Item  : in out Text_Screen;
      Lines : Natural);

   overriding procedure Set_Window
     (Item   : in out Text_Screen;
      Window : Z_Machine.IO.Window_Number);

   overriding procedure Read_Line
     (Item : in out Text_Screen;
      Text : out String;
      Last : out Natural);

   procedure Flush (Item : in out Text_Screen'Class);
   --  Write the held line, if there is one, and end it.

   function Image (Value : Integer) return String;
   --  Value with no leading space.

   function Load_Story (Path : String) return Z_Machine.Byte_Array;

   End_Of_Script : exception;

   -----------
   -- Flush --
   -----------

   procedure Flush (Item : in out Text_Screen'Class) is
   begin
      if Length (Item.Line) > 0 then
         Ada.Text_IO.Put_Line (To_String (Item.Line));
         Item.Line := Null_Unbounded_String;
      end if;
   end Flush;

   -----------
   -- Image --
   -----------

   function Image (Value : Integer) return String is
      Result : constant String := Integer'Image (Value);
   begin
      return (if Value < 0 then Result
              else Result (Result'First + 1 .. Result'Last));
   end Image;

   ----------------
   -- Load_Story --
   ----------------

   function Load_Story (Path : String) return Z_Machine.Byte_Array is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Open (File, In_File, Path);
      declare
         Size   : constant Ada.Streams.Stream_Element_Offset :=
                    Ada.Streams.Stream_Element_Offset (Ada.Streams.Stream_IO
                                                       .Size (File));
         Buffer : Ada.Streams.Stream_Element_Array (1 .. Size);
         Last   : Ada.Streams.Stream_Element_Offset;
         Result : Z_Machine.Byte_Array (0 .. Z_Machine.Address (Size) - 1);
      begin
         Read (File, Buffer, Last);
         Close (File);
         for I in Result'Range loop
            Result (I) :=
              Z_Machine.Byte
                (Buffer (Ada.Streams.Stream_Element_Offset (I) + 1));
         end loop;
         return Result;
      end;
   end Load_Story;

   -------------------
   -- Put_Character --
   -------------------

   overriding procedure Put_Character
     (Item : in out Text_Screen;
      Code : Z_Machine.ZSCII)
   is
   begin
      if Code = 13 then
         Ada.Text_IO.Put_Line (To_String (Item.Line));
         Item.Line := Null_Unbounded_String;
      elsif Code in 32 .. 126 then
         Append (Item.Line, Character'Val (Code));
      else
         Append (Item.Line, "?");
      end if;
   end Put_Character;

   ---------------
   -- Read_Line --
   ---------------

   overriding procedure Read_Line
     (Item : in out Text_Screen;
      Text : out String;
      Last : out Natural)
   is
   begin
      if Ada.Text_IO.End_Of_File (Item.Commands) then
         raise End_Of_Script;
      end if;

      declare
         Command : constant String := Ada.Text_IO.Get_Line (Item.Commands);
         Length  : constant Natural := Natural'Min (Command'Length,
                                                    Text'Length);
      begin
         Text (Text'First .. Text'First + Length - 1) :=
           Command (Command'First .. Command'First + Length - 1);
         Last := Text'First + Length - 1;
         Append (Item.Line, Command (Command'First
                                     .. Command'First + Length - 1));
         Flush (Item);
      end;
   end Read_Line;

   ----------------
   -- Set_Window --
   ----------------

   overriding procedure Set_Window
     (Item   : in out Text_Screen;
      Window : Z_Machine.IO.Window_Number)
   is
   begin
      Flush (Item);
      Ada.Text_IO.Put_Line ("[window" & Window'Image & "]");
   end Set_Window;

   -----------------
   -- Show_Status --
   -----------------

   overriding procedure Show_Status
     (Item     : in out Text_Screen;
      Location : String;
      Kind     : Z_Machine.IO.Status_Kind;
      First    : Integer;
      Second   : Integer)
   is
      pragma Unreferenced (Item);
      use all type Z_Machine.IO.Status_Kind;
   begin
      Ada.Text_IO.Put_Line
        ("[" & Location
         & (case Kind is
              when Score_And_Moves =>
                " | Score: " & Image (First) & " | Moves: " & Image (Second),
              when Hours_And_Minutes =>
                " | Time: " & Image (First) & ":" & Image (Second))
         & "]");
   end Show_Status;

   ------------------
   -- Split_Window --
   ------------------

   overriding procedure Split_Window
     (Item  : in out Text_Screen;
      Lines : Natural)
   is
   begin
      Flush (Item);
      Ada.Text_IO.Put_Line ("[split" & Lines'Image & "]");
   end Split_Window;

   Machine : Z_Machine.Execution.Machine;
   Screen  : Text_Screen;

begin
   if Ada.Command_Line.Argument_Count not in 2 .. 3 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: test_aragain STORY COMMANDS [SEED]");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   Ada.Text_IO.Open (Screen.Commands, Ada.Text_IO.In_File,
                     Ada.Command_Line.Argument (2));

   Z_Machine.Execution.Start
     (Machine,
      Load_Story (Ada.Command_Line.Argument (1)),
      (if Ada.Command_Line.Argument_Count = 3
       then Positive'Value (Ada.Command_Line.Argument (3))
       else 1));

   Z_Machine.Execution.Run (Machine, Screen);
   Flush (Screen);
   Ada.Text_IO.Put_Line ("[quit]");

exception
   when End_Of_Script =>
      Flush (Screen);
      Ada.Text_IO.Put_Line ("[end of script]");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   when E : Z_Machine.Machine_Error =>
      Flush (Screen);
      Ada.Text_IO.Put_Line
        ("[error: " & Ada.Exceptions.Exception_Message (E) & "]");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end Test_Aragain;
