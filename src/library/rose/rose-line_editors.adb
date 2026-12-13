with Ada.Streams;

with Rose.Interfaces.Streams.Writer;
with Rose.Keys;
with Rose.Words;

package body Rose.Line_Editors is

   use type Rose.Words.Word;

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Terminals renames Rose.Interfaces.Screens.Terminal;

   subtype Interpreter_Class is Interpreters.Interpreter_Object'Class;
   subtype Terminal_Class is Terminals.Terminal_Object'Class;

   --  The keys, as Read_Key gives them: a control character for Ctrl
   --  with a letter (ADR 0011), Return as a line feed, and Backspace as
   --  Ctrl-H (Rose.Keys). Some terminals send DEL for Backspace, so it
   --  rubs out too; the Delete key is a named key.

   Ctrl_A          : constant Rose.Words.Word := 1;
   Ctrl_C          : constant Rose.Words.Word := 3;
   Ctrl_D          : constant Rose.Words.Word := 4;
   Ctrl_E          : constant Rose.Words.Word := 5;
   Backspace       : constant Rose.Words.Word := 8;
   Tab             : constant Rose.Words.Word := 9;
   Line_Feed       : constant Rose.Words.Word := 10;
   Carriage_Return : constant Rose.Words.Word := 13;
   Ctrl_U          : constant Rose.Words.Word := 21;
   Ctrl_W          : constant Rose.Words.Word := 23;
   DEL             : constant Rose.Words.Word := 127;

   BS : constant Character := Character'Val (8);
   LF : constant Character := Character'Val (10);

   --  The line is drawn with nothing but the text written to the
   --  terminal: a backspace moves the cursor back one cell, to the end of
   --  the row above from the start of a row, and to the character just
   --  written from after one in the last column (Text_Console.Cells).
   --  Writing N characters and then N backspaces puts the cursor back
   --  where it was, however the line wraps, so the front end needn't
   --  know where on the screen the line is.

   type Editor_State is
      record
         Line   : String (1 .. Max_Line_Length);
         Last   : Natural := 0;
         Cursor : Natural := 0;
         Tabs   : Natural := 0;
      end record;
   --  The line typed so far, Line (1 .. Last), with the cursor after
   --  Line (Cursor), and how many times Tab has been pressed since the
   --  last other key.

   type Key_Action is (Keep_Reading, Run_Line, Cancel_Line, End_Input);
   --  What a key asks the front end to do next.

   procedure Back
     (Terminal : in out Terminal_Class;
      Count    : Natural);
   --  Move the cursor on the screen back by Count characters.

   procedure Complete
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : in out Editor_State);
   --  Tab: complete the word before the cursor.

   procedure Delete
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      From     : Natural;
      Count    : Natural);
   --  Delete Count characters after From, and leave the cursor at From.

   procedure Draw_Tail
     (Terminal : in out Terminal_Class;
      State    : Editor_State;
      Erased   : Natural);
   --  Draw the line from the cursor to its end, then blank the Erased
   --  cells after that, which the line no longer covers, and move the
   --  cursor on the screen back to where it was.

   procedure Edit
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : in out Editor_State;
      Key         : Rose.Words.Word;
      Modifiers   : Rose.Words.Word;
      Action      : out Key_Action);
   --  Act on one key.

   function Execute
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      Line        : String)
      return Interpreters.Execute_Result;
   --  Run Line, with line editing and echo on while it runs, and the
   --  attributes off afterwards.

   procedure Insert
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Text     : String);
   --  Insert Text at the cursor, as much of it as fits, and leave the
   --  cursor after it.

   procedure List_Candidates
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : Editor_State;
      Count       : Positive);
   --  Show the candidates under the line, in columns, then the prompt and
   --  the line again, with the cursor where it was.

   procedure Move_To
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Position : Natural);
   --  Move the cursor to after Line (Position).

   procedure Put
     (Terminal : in out Terminal_Class;
      Text     : String);
   --  Write Text to the terminal.

   procedure Replace_Word
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Start    : Natural;
      Text     : String);
   --  Replace the line from after Start to the cursor with Text, and
   --  leave the cursor after it.

   function Word_Start (State : Editor_State) return Natural;
   --  Where the word before the cursor starts, for Ctrl-W: after the last
   --  space before it, skipping the spaces just before the cursor.

   ----------
   -- Back --
   ----------

   procedure Back
     (Terminal : in out Terminal_Class;
      Count    : Natural)
   is
   begin
      Put (Terminal, (1 .. Count => BS));
   end Back;

   --------------
   -- Complete --
   --------------

   procedure Complete
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : in out Editor_State)
   is
      Count : constant Natural :=
                Interpreter.Complete (State.Line (1 .. State.Last),
                                      State.Cursor);
      Start : Natural;
   begin
      if Count = 0 then
         return;
      end if;

      Start := Natural'Min (Interpreter.Completion_Start, State.Cursor);

      if Count = 1 then
         Replace_Word
           (Terminal, State, Start,
            Interpreter.Candidate (1) & Interpreter.Candidate_Suffix (1));
         State.Tabs := 0;
         return;
      end if;

      declare
         Prefix      : String (1 .. Max_Line_Length);
         Prefix_Last : Natural;
      begin
         declare
            First : constant String := Interpreter.Candidate (1);
         begin
            Prefix_Last := Natural'Min (First'Length, Max_Line_Length);
            Prefix (1 .. Prefix_Last) :=
              First (First'First .. First'First + Prefix_Last - 1);
         end;

         for Index in 2 .. Count loop
            declare
               Candidate : constant String := Interpreter.Candidate (Index);
               Same      : Natural := 0;
            begin
               while Same < Prefix_Last
                 and then Same < Candidate'Length
                 and then Prefix (Same + 1) =
                            Candidate (Candidate'First + Same)
               loop
                  Same := Same + 1;
               end loop;
               Prefix_Last := Same;
            end;
         end loop;

         if Prefix_Last > State.Cursor - Start then
            Replace_Word (Terminal, State, Start, Prefix (1 .. Prefix_Last));
         elsif State.Tabs >= 2 then
            List_Candidates (Terminal, Interpreter, State, Count);
            State.Tabs := 0;
         end if;
      end;
   end Complete;

   ------------
   -- Delete --
   ------------

   procedure Delete
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      From     : Natural;
      Count    : Natural)
   is
   begin
      if Count = 0 then
         return;
      end if;

      Move_To (Terminal, State, From);
      State.Line (From + 1 .. State.Last - Count) :=
        State.Line (From + Count + 1 .. State.Last);
      State.Last := State.Last - Count;
      Draw_Tail (Terminal, State, Count);
   end Delete;

   ---------------
   -- Draw_Tail --
   ---------------

   procedure Draw_Tail
     (Terminal : in out Terminal_Class;
      State    : Editor_State;
      Erased   : Natural)
   is
   begin
      Put (Terminal,
           State.Line (State.Cursor + 1 .. State.Last)
           & (1 .. Erased => ' '));
      Back (Terminal, State.Last - State.Cursor + Erased);
   end Draw_Tail;

   ----------
   -- Edit --
   ----------

   procedure Edit
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : in out Editor_State;
      Key         : Rose.Words.Word;
      Modifiers   : Rose.Words.Word;
      Action      : out Key_Action)
   is
   begin
      Action := Keep_Reading;

      if Key = Tab then
         State.Tabs := State.Tabs + 1;
         Complete (Terminal, Interpreter, State);
         return;
      end if;

      State.Tabs := 0;

      if (Modifiers and Rose.Keys.Alt) /= 0
        or else Key > Rose.Keys.Key_Code'Last
      then
         return;
      end if;

      if Key = Rose.Keys.Left then
         if State.Cursor > 0 then
            Move_To (Terminal, State, State.Cursor - 1);
         end if;
      elsif Key = Rose.Keys.Right then
         if State.Cursor < State.Last then
            Move_To (Terminal, State, State.Cursor + 1);
         end if;
      elsif Key = Rose.Keys.Home or else Key = Ctrl_A then
         Move_To (Terminal, State, 0);
      elsif Key = Rose.Keys.End_Key or else Key = Ctrl_E then
         Move_To (Terminal, State, State.Last);
      elsif Key = Rose.Keys.Delete then
         if State.Cursor < State.Last then
            Delete (Terminal, State, State.Cursor, 1);
         end if;
      elsif Rose.Keys.Is_Named (Key) then
         null;
      elsif Key in 32 .. 126 then
         if (Modifiers and Rose.Keys.Control) = 0 then
            Insert (Terminal, State, (1 => Character'Val (Key)));
         end if;
      elsif Key = Line_Feed or else Key = Carriage_Return then
         Action := Run_Line;
      elsif Key = Backspace or else Key = DEL then
         if State.Cursor > 0 then
            Delete (Terminal, State, State.Cursor - 1, 1);
         end if;
      elsif Key = Ctrl_U then
         Delete (Terminal, State, 0, State.Cursor);
      elsif Key = Ctrl_W then
         declare
            Start : constant Natural := Word_Start (State);
         begin
            Delete (Terminal, State, Start, State.Cursor - Start);
         end;
      elsif Key = Ctrl_C then
         Action := Cancel_Line;
      elsif Key = Ctrl_D then

         --  As the line discipline does, Ctrl-D in a line that is partly
         --  typed doesn't end the input. It isn't a line break either,
         --  since the line isn't given to anything until Return.

         if State.Last = 0 then
            Action := End_Input;
         end if;
      end if;
   end Edit;

   -------------
   -- Execute --
   -------------

   function Execute
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      Line        : String)
      return Interpreters.Execute_Result
   is
      Result : Interpreters.Execute_Result;
   begin
      Terminal.Enable_Line_Editing;
      Terminal.Enable_Echo;
      Result :=
        Interpreter.Execute
          (Line,
           Rose.Interfaces.Streams.Writer.Writer_Object'Class (Terminal));
      Terminal.Set_Attributes (Bold => False, Reverse_Video => False);
      return Result;
   end Execute;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Text     : String)
   is
      Count     : constant Natural :=
                    Natural'Min (Text'Length, Max_Line_Length - State.Last);
      At_Cursor : constant Natural := State.Cursor;
   begin
      if Count = 0 then
         return;
      end if;

      State.Line (At_Cursor + Count + 1 .. State.Last + Count) :=
        State.Line (At_Cursor + 1 .. State.Last);
      State.Line (At_Cursor + 1 .. At_Cursor + Count) :=
        Text (Text'First .. Text'First + Count - 1);
      State.Last := State.Last + Count;
      State.Cursor := At_Cursor + Count;
      Put (Terminal, Text (Text'First .. Text'First + Count - 1));
      Draw_Tail (Terminal, State, 0);
   end Insert;

   ---------------------
   -- List_Candidates --
   ---------------------

   procedure List_Candidates
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : Editor_State;
      Count       : Positive)
   is
      Columns     : Rose.Words.Word;
      Rows        : Rose.Words.Word;
      pragma Warnings (Off, Rows);
      Width       : Natural := 0;
      Per_Row     : Positive := 1;
      Screen_Wide : Natural;
   begin
      Terminal.Get_Size (Columns, Rows);
      Screen_Wide :=
        (if Columns = 0 or else Columns > 1000 then 80
         else Natural (Columns));

      for Index in 1 .. Count loop
         Width :=
           Natural'Max (Width, Interpreter.Candidate (Index)'Length);
      end loop;
      Width := Width + 2;

      --  A row is kept short of the last column, so that the line break
      --  after it doesn't leave a blank row.

      if Width < Screen_Wide then
         Per_Row := Positive'Max (1, (Screen_Wide - 1) / Width);
      end if;

      --  The list starts below the whole line, wherever the cursor is.

      Put (Terminal, State.Line (State.Cursor + 1 .. State.Last) & LF);
      for Index in 1 .. Count loop
         declare
            Candidate : constant String := Interpreter.Candidate (Index);
            Padding   : constant String
              (1 .. Natural'Max (0, Width - Candidate'Length)) :=
                (others => ' ');
         begin
            if Index mod Per_Row = 0 or else Index = Count then
               Put (Terminal, Candidate & LF);
            else
               Put (Terminal, Candidate & Padding);
            end if;
         end;
      end loop;

      Put (Terminal, Interpreter.Prompt);
      Put (Terminal, State.Line (1 .. State.Last));
      Back (Terminal, State.Last - State.Cursor);
   end List_Candidates;

   -------------
   -- Move_To --
   -------------

   procedure Move_To
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Position : Natural)
   is
   begin
      if Position < State.Cursor then
         Back (Terminal, State.Cursor - Position);
      else
         Put (Terminal, State.Line (State.Cursor + 1 .. Position));
      end if;
      State.Cursor := Position;
   end Move_To;

   ---------
   -- Put --
   ---------

   procedure Put
     (Terminal : in out Terminal_Class;
      Text     : String)
   is
      use Ada.Streams;
      Buffer : Stream_Element_Array (1 .. Text'Length);
   begin
      if Text'Length = 0 then
         return;
      end if;

      for Index in Text'Range loop
         Buffer (Stream_Element_Offset (Index - Text'First + 1)) :=
           Character'Pos (Text (Index));
      end loop;
      Terminal.Write (Buffer);
   end Put;

   ------------------
   -- Replace_Word --
   ------------------

   procedure Replace_Word
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Start    : Natural;
      Text     : String)
   is
      Same : Natural := 0;
   begin

      --  Only the part after what is already typed is redrawn, so that a
      --  completion that extends the word just adds to it.

      while Start + Same < State.Cursor
        and then Same < Text'Length
        and then State.Line (Start + Same + 1) = Text (Text'First + Same)
      loop
         Same := Same + 1;
      end loop;

      Delete (Terminal, State, Start + Same, State.Cursor - (Start + Same));
      Insert (Terminal, State, Text (Text'First + Same .. Text'Last));
   end Replace_Word;

   ---------
   -- Run --
   ---------

   procedure Run
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class)
   is
      use all type Interpreters.Execute_Result;
      State   : Editor_State;
      In_Form : Boolean := False;
      Action  : Key_Action;
      Result  : Interpreters.Execute_Result;
   begin
      loop
         Put (Terminal, Interpreter.Prompt);
         State.Last := 0;
         State.Cursor := 0;
         State.Tabs := 0;
         Terminal.Disable_Line_Editing;

         loop
            declare
               Key       : Rose.Words.Word;
               Modifiers : Rose.Words.Word;
            begin
               Terminal.Read_Key (Key, Modifiers);
               Edit (Terminal, Interpreter, State, Key, Modifiers, Action);
            end;
            exit when Action /= Keep_Reading;
         end loop;

         --  Whatever is written next goes after the whole line, wherever
         --  the cursor was in it.

         Move_To (Terminal, State, State.Last);

         case Action is
            when Keep_Reading =>
               null;

            when Run_Line =>
               Put (Terminal, (1 => LF));
               Result :=
                 Execute (Terminal, Interpreter, State.Line (1 .. State.Last));
               exit when Result = Finished;
               In_Form := Result = More;

            when Cancel_Line =>
               Put (Terminal, "^C" & LF);
               if In_Form then
                  Interpreter.Discard;
                  In_Form := False;
               end if;

            when End_Input =>
               Put (Terminal, (1 => LF));
               Interpreter.End_Of_Input;
               Result := Execute (Terminal, Interpreter, "");
               exit when Result = Finished;
               In_Form := Result = More;
         end case;
      end loop;

      Terminal.Enable_Line_Editing;
      Terminal.Enable_Echo;
   end Run;

   ----------------
   -- Word_Start --
   ----------------

   function Word_Start (State : Editor_State) return Natural is
      Last : Natural := State.Cursor;
   begin
      while Last > 0 and then State.Line (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      while Last > 0 and then State.Line (Last) /= ' ' loop
         Last := Last - 1;
      end loop;
      return Last;
   end Word_Start;

end Rose.Line_Editors;
