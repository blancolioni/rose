with Ada.Streams;

with Rose.Capabilities;
with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Streams.Writer;
with Rose.Line_Editors;

procedure Rose.Core.Line_Editor_Test
  (Console : in out Rose.Interfaces.Screens.Terminal.Terminal_Object'Class)
is

   --  An interpreter in this process, so that the front end's editing
   --  can be tried at the console before anything serves
   --  Commands.Interpreter (#1554).

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;

   type Word_Index is range 1 .. 4;

   type Word_Text is access constant String;

   Apple  : aliased constant String := "apple";
   Applet : aliased constant String := "applet";
   Banana : aliased constant String := "banana";
   Docs   : aliased constant String := "docs";

   Words : constant array (Word_Index) of Word_Text :=
             (Apple'Access, Applet'Access, Banana'Access, Docs'Access);

   type Match_Array is array (1 .. 4) of Word_Index;

   type Test_Interpreter is
     limited new Interpreters.Interpreter_Object with
      record
         Matches     : Match_Array := (others => 1);
         Match_Count : Natural := 0;
         Start       : Natural := 0;
         Ended       : Boolean := False;
      end record;

   overriding function Interpreter_Cap
     (Item : in out Test_Interpreter)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding function Execute
     (Item   : in out Test_Interpreter;
      Line   : String;
      Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class)
      return Interpreters.Execute_Result;

   overriding function Prompt
     (Item : in out Test_Interpreter)
      return String
   is ("line> ");

   overriding function Complete
     (Item   : in out Test_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural;

   overriding function Completion_Start
     (Item : in out Test_Interpreter)
      return Natural
   is (Item.Start);

   overriding function Candidate
     (Item  : in out Test_Interpreter;
      Index : Positive)
      return String
   is (Words (Item.Matches (Index)).all);

   overriding function Candidate_Suffix
     (Item  : in out Test_Interpreter;
      Index : Positive)
      return String
   is (if Item.Matches (Index) = 4 then "/" else " ");

   overriding procedure Discard (Item : in out Test_Interpreter) is null;

   overriding procedure End_Of_Input (Item : in out Test_Interpreter);

   --------------
   -- Complete --
   --------------

   overriding function Complete
     (Item   : in out Test_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is
      Start : Natural := Cursor;
   begin
      while Start > 0 and then Line (Line'First + Start - 1) /= ' ' loop
         Start := Start - 1;
      end loop;

      Item.Start := Start;
      Item.Match_Count := 0;

      declare
         Prefix : String renames
                    Line (Line'First + Start .. Line'First + Cursor - 1);
      begin
         for Index in Word_Index loop
            declare
               Word : String renames Words (Index).all;
            begin
               if Word'Length >= Prefix'Length
                 and then Word (Word'First .. Word'First + Prefix'Length - 1)
                 = Prefix
               then
                  Item.Match_Count := Item.Match_Count + 1;
                  Item.Matches (Item.Match_Count) := Index;
               end if;
            end;
         end loop;
      end;

      return Item.Match_Count;
   end Complete;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Test_Interpreter) is
   begin
      Item.Ended := True;
   end End_Of_Input;

   -------------
   -- Execute --
   -------------

   overriding function Execute
     (Item   : in out Test_Interpreter;
      Line   : String;
      Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class)
      return Interpreters.Execute_Result
   is
      use Ada.Streams;
      Text   : constant String := "ran " & Line & Character'Val (10);
      Buffer : Stream_Element_Array (1 .. Text'Length);
   begin
      if Item.Ended or else Line = "quit" then
         return Interpreters.Finished;
      end if;

      for Index in Text'Range loop
         Buffer (Stream_Element_Offset (Index - Text'First + 1)) :=
           Character'Pos (Text (Index));
      end loop;
      Output.Write (Buffer);
      return Interpreters.Done;
   end Execute;

   Interpreter : Test_Interpreter;

begin
   Rose.Line_Editors.Run (Console, Interpreter);
end Rose.Core.Line_Editor_Test;
