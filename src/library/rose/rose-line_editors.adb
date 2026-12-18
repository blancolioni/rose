with Ada.Streams;
with Ada.Unchecked_Deallocation;

with Rose.Interfaces.Streams.Writer;
with Rose.Keys;
with Rose.Line_Editors.Lines;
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
   --  rubs out too; the Delete key is a named key. The keys that edit the
   --  line are Rose.Line_Editors.Lines's (#1675); these are the rest, and
   --  the ones that a search reads.

   Ctrl_C    : constant Rose.Words.Word := 3;
   Ctrl_D    : constant Rose.Words.Word := 4;
   Ctrl_G    : constant Rose.Words.Word := 7;
   Backspace : constant Rose.Words.Word := 8;
   Tab       : constant Rose.Words.Word := 9;
   Ctrl_N    : constant Rose.Words.Word := 14;
   Ctrl_P    : constant Rose.Words.Word := 16;
   Ctrl_R    : constant Rose.Words.Word := 18;
   Escape    : constant Rose.Words.Word := 27;
   DEL       : constant Rose.Words.Word := 127;

   BS : constant Character := Character'Val (8);
   LF : constant Character := Character'Val (10);

   --  The line is drawn with nothing but the text written to the
   --  terminal: a backspace moves the cursor back one cell, to the end of
   --  the row above from the start of a row, and to the character just
   --  written from after one in the last column (Text_Console.Cells).
   --  Writing N characters and then N backspaces puts the cursor back
   --  where it was, however the line wraps, so the front end needn't
   --  know where on the screen the line is.

   Max_Prompt_Length : constant := 200;
   --  The longest prompt that is shown; a longer one is cut short.

   Max_Search_Length : constant := 80;
   --  The longest text that Ctrl-R searches for.

   type Line_Entry is
      record
         First  : Positive := 1;
         Length : Natural := 0;
      end record;

   type Line_Entries is array (1 .. Max_History_Lines) of Line_Entry;

   type History_Store is
      record
         Text        : String (1 .. History_Characters);
         Used        : Natural := 0;
         Lines       : Line_Entries;
         Count       : Natural := 0;
         Typed       : String (1 .. Max_Line_Length);
         Typed_Last  : Natural := 0;
         Before      : String (1 .. Max_Line_Length);
         Before_Last : Natural := 0;
      end record;
   --  The lines that have run, oldest first, in Text (1 .. Used), and
   --  where each one is. Typed is the line that was being typed when Up
   --  was first pressed, and Before the line as it was when Ctrl-R was.
   --  It is allocated, rather than on the stack, for its size.

   type History_Access is access History_Store;

   procedure Free is
     new Ada.Unchecked_Deallocation (History_Store, History_Access);

   type Editor_State is
      record
         Edited        : Lines.Line_Buffer (Max_Line_Length);
         Tabs          : Natural := 0;
         Prompt        : String (1 .. Max_Prompt_Length);
         Prompt_Last   : Natural := 0;
         Lead_Length   : Natural := 0;
         History       : History_Access;
         Position      : Positive := 1;
         Searching     : Boolean := False;
         Search        : String (1 .. Max_Search_Length);
         Search_Last   : Natural := 0;
         Found         : Natural := 0;
         Failed        : Boolean := False;
         Before_Cursor : Natural := 0;
      end record;
   --  The line typed so far, and its cursor (Rose.Line_Editors.Lines), and
   --  how many times Tab has been pressed since the last other key.
   --  Lead_Length characters are shown before the line: the prompt, or
   --  the search's while one is shown.
   --
   --  Position is the line of the history being shown, or Count + 1 for
   --  the line being typed. While Searching, Search (1 .. Search_Last) is
   --  the text to find, Found the newest line that has it, or 0 before
   --  one is found, and Failed tells whether the last key found none.

   function Line_Of (State : Editor_State) return String
   is (Lines.Text (State.Edited));
   --  The line typed so far, indexed from 1.

   function Last_Of (State : Editor_State) return Natural
   is (Lines.Length (State.Edited));
   --  The length of the line.

   function Cursor_Of (State : Editor_State) return Natural
   is (Lines.Cursor (State.Edited));
   --  The cursor is after Line_Of (State) (1 .. Cursor_Of (State)).

   type Key_Action is (Keep_Reading, Run_Line, Cancel_Line, End_Input);
   --  What a key asks the front end to do next.

   procedure Add_To_History
     (History : History_Access;
      Line    : String);
   --  Keep Line, unless it is empty or the same as the line before it,
   --  dropping the oldest lines to make room.

   procedure Back
     (Terminal : in out Terminal_Class;
      Count    : Natural);
   --  Move the cursor on the screen back by Count characters.

   procedure Complete
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      State       : in out Editor_State);
   --  Tab: complete the word before the cursor.

   function Contains
     (Text    : String;
      Pattern : String)
      return Boolean;
   --  Whether Pattern is somewhere in Text.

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

   procedure End_Search
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State);
   --  Stop searching, keep the line that was found, and show the prompt
   --  again before it.

   function Execute
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      Line        : String;
      Interrupt   : Rose.Capabilities.Capability)
      return Interpreters.Execute_Result;
   --  Run Line, with line editing and echo on while it runs, and the
   --  attributes off afterwards. Interrupt, unless it is null, is the
   --  terminal's interrupt while it runs (#1579).

   function Find_Match
     (State : Editor_State;
      From  : Natural)
      return Natural;
   --  The newest line of the history, from From back, that has the
   --  search text, or 0 if none has.

   function History_Line
     (History : History_Access;
      Index   : Positive)
      return String;
   --  A line of the history, the oldest first.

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

   procedure Recall
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Position : Positive);
   --  Up and Down: show the history's line at Position, or the line that
   --  was being typed for Count + 1, with the cursor at its end.

   procedure Replace_Word
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Start    : Natural;
      Text     : String);
   --  Replace the line from after Start to the cursor with Text, and
   --  leave the cursor after it.

   procedure Search_Edit
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Key      : Rose.Words.Word;
      Handled  : out Boolean);
   --  Act on a key while a search is shown. A key that doesn't search
   --  ends the search, and isn't Handled, so that it edits the line that
   --  was found.

   function Search_Lead (State : Editor_State) return String;
   --  What is shown before the line while searching.

   procedure Show
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Lead     : String;
      Text     : String;
      Cursor   : Natural);
   --  Show Lead and Text in place of what is shown, as the lead and the
   --  line, with the cursor after Text (Cursor).

   procedure Show_Prompt
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Text     : String;
      Cursor   : Natural);
   --  Show the prompt and Text, with the cursor after Text (Cursor).

   --------------------
   -- Add_To_History --
   --------------------

   procedure Add_To_History
     (History : History_Access;
      Line    : String)
   is
   begin
      if Line'Length = 0
        or else (History.Count > 0
                 and then History_Line (History, History.Count) = Line)
      then
         return;
      end if;

      while History.Count = Max_History_Lines
        or else History.Used + Line'Length > History_Characters
      loop
         declare
            Oldest : constant Natural := History.Lines (1).Length;
         begin
            History.Text (1 .. History.Used - Oldest) :=
              History.Text (Oldest + 1 .. History.Used);
            History.Used := History.Used - Oldest;
            History.Lines (1 .. History.Count - 1) :=
              History.Lines (2 .. History.Count);
            History.Count := History.Count - 1;
            for Index in 1 .. History.Count loop
               History.Lines (Index).First :=
                 History.Lines (Index).First - Oldest;
            end loop;
         end;
      end loop;

      History.Text (History.Used + 1 .. History.Used + Line'Length) := Line;
      History.Count := History.Count + 1;
      History.Lines (History.Count) :=
        (First => History.Used + 1, Length => Line'Length);
      History.Used := History.Used + Line'Length;
   end Add_To_History;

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
                Interpreter.Complete (Line_Of (State),
                                      Cursor_Of (State));
      Start : Natural;
   begin
      if Count = 0 then
         return;
      end if;

      Start := Natural'Min (Interpreter.Completion_Start, Cursor_Of (State));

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

         if Prefix_Last > Cursor_Of (State) - Start then
            Replace_Word (Terminal, State, Start, Prefix (1 .. Prefix_Last));
         elsif State.Tabs >= 2 then
            List_Candidates (Terminal, Interpreter, State, Count);
            State.Tabs := 0;
         end if;
      end;
   end Complete;

   --------------
   -- Contains --
   --------------

   function Contains
     (Text    : String;
      Pattern : String)
      return Boolean
   is
   begin
      if Pattern'Length = 0 then
         return True;
      end if;

      for Start in Text'First .. Text'Last - Pattern'Length + 1 loop
         if Text (Start .. Start + Pattern'Length - 1) = Pattern then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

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
      Lines.Delete (State.Edited, From, Count);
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
           Line_Of (State) (Cursor_Of (State) + 1 .. Last_Of (State))
           & (1 .. Erased => ' '));
      Back (Terminal, Last_Of (State) - Cursor_Of (State) + Erased);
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
      Newest : constant Positive := State.History.Count + 1;
   begin
      Action := Keep_Reading;

      if State.Searching then
         declare
            Handled : Boolean;
         begin
            Search_Edit (Terminal, State, Key, Handled);
            if Handled then
               return;
            end if;
         end;
      end if;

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

      if Key = Rose.Keys.Up or else Key = Ctrl_P then
         if State.Position > 1 then
            if State.Position = Newest then
               State.History.Typed (1 .. Last_Of (State)) :=
                 Line_Of (State);
               State.History.Typed_Last := Last_Of (State);
            end if;
            Recall (Terminal, State, State.Position - 1);
         end if;
      elsif Key = Rose.Keys.Down or else Key = Ctrl_N then
         if State.Position < Newest then
            Recall (Terminal, State, State.Position + 1);
         end if;
      elsif Key = Ctrl_R then

         --  The line being typed is kept, as Up keeps it, so that Down
         --  brings it back after a line that was found.

         if State.Position = Newest then
            State.History.Typed (1 .. Last_Of (State)) :=
              Line_Of (State);
            State.History.Typed_Last := Last_Of (State);
         end if;
         State.History.Before (1 .. Last_Of (State)) :=
           Line_Of (State);
         State.History.Before_Last := Last_Of (State);
         State.Before_Cursor := Cursor_Of (State);
         State.Searching := True;
         State.Search_Last := 0;
         State.Found := 0;
         State.Failed := False;
         Show (Terminal, State, Search_Lead (State),
               Line_Of (State), Cursor_Of (State));
      elsif Key = Ctrl_C then
         Action := Cancel_Line;
      elsif Key = Ctrl_D then

         --  As the line discipline does, Ctrl-D in a line that is partly
         --  typed doesn't end the input. It isn't a line break either,
         --  since the line isn't given to anything until Return.

         if Last_Of (State) = 0 then
            Action := End_Input;
         end if;
      else
         declare
            Command   : constant Lines.Command :=
              Lines.Command_Of (Key, Modifiers);
            At_Cursor : constant Natural := Cursor_Of (State);
         begin
            case Command is
               when Lines.No_Command =>
                  null;

               --  Only printable ASCII goes in the line, until the console
               --  is a stream of code points (#140).

               when Lines.Insert_Character =>
                  if Key in 32 .. 126 then
                     Insert (Terminal, State, (1 => Character'Val (Key)));
                  end if;
               when Lines.Move_Left =>
                  Move_To (Terminal, State,
                           Lines.Previous (State.Edited, At_Cursor));
               when Lines.Move_Right =>
                  Move_To (Terminal, State,
                           Lines.Next (State.Edited, At_Cursor));
               when Lines.Move_Home =>
                  Move_To (Terminal, State, 0);
               when Lines.Move_End =>
                  Move_To (Terminal, State, Last_Of (State));
               when Lines.Delete_Back =>
                  declare
                     Start : constant Natural :=
                       Lines.Previous (State.Edited, At_Cursor);
                  begin
                     Delete (Terminal, State, Start, At_Cursor - Start);
                  end;
               when Lines.Delete_Forward =>
                  Delete (Terminal, State, At_Cursor,
                          Lines.Next (State.Edited, At_Cursor) - At_Cursor);
               when Lines.Delete_To_Start =>
                  Delete (Terminal, State, 0, At_Cursor);
               when Lines.Delete_Word =>
                  declare
                     Start : constant Natural :=
                       Lines.Word_Start (State.Edited);
                  begin
                     Delete (Terminal, State, Start, At_Cursor - Start);
                  end;
               when Lines.Accept_Line =>
                  Action := Run_Line;
            end case;
         end;
      end if;
   end Edit;

   ----------------
   -- End_Search --
   ----------------

   procedure End_Search
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State)
   is
   begin
      State.Searching := False;
      if State.Found > 0 then
         State.Position := State.Found;
      end if;
      Show_Prompt (Terminal, State, Line_Of (State),
                   Cursor_Of (State));
   end End_Search;

   -------------
   -- Execute --
   -------------

   function Execute
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      Line        : String;
      Interrupt   : Rose.Capabilities.Capability)
      return Interpreters.Execute_Result
   is
      use type Rose.Capabilities.Capability;
      Has_Interrupt : constant Boolean :=
        Interrupt /= Rose.Capabilities.Null_Capability;
      Result        : Interpreters.Execute_Result;
   begin
      Terminal.Enable_Line_Editing;
      Terminal.Enable_Echo;
      if Has_Interrupt then
         Terminal.Set_Interrupt (Interrupt);
      end if;

      begin
         Result :=
           Interpreter.Execute
             (Line,
              Rose.Interfaces.Streams.Writer.Writer_Object'Class (Terminal));
      exception
         when others =>
            if Has_Interrupt then
               Terminal.Set_Interrupt (Rose.Capabilities.Null_Capability);
            end if;
            raise;
      end;

      if Has_Interrupt then
         Terminal.Set_Interrupt (Rose.Capabilities.Null_Capability);
      end if;
      Terminal.Set_Attributes (Bold => False, Reverse_Video => False);
      return Result;
   end Execute;

   ----------------
   -- Find_Match --
   ----------------

   function Find_Match
     (State : Editor_State;
      From  : Natural)
      return Natural
   is
   begin
      for Index in reverse 1 .. Natural'Min (From, State.History.Count) loop
         if Contains (History_Line (State.History, Index),
                      State.Search (1 .. State.Search_Last))
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Find_Match;

   ------------------
   -- History_Line --
   ------------------

   function History_Line
     (History : History_Access;
      Index   : Positive)
      return String
   is
      Item : Line_Entry renames History.Lines (Index);
   begin
      return History.Text (Item.First .. Item.First + Item.Length - 1);
   end History_Line;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Text     : String)
   is
      At_Cursor : constant Natural := Cursor_Of (State);
      Count     : Natural;
   begin
      Lines.Insert (State.Edited, Text);
      Count := Cursor_Of (State) - At_Cursor;
      if Count = 0 then
         return;
      end if;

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

      Put (Terminal,
           Line_Of (State) (Cursor_Of (State) + 1 .. Last_Of (State)) & LF);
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

      Put (Terminal, State.Prompt (1 .. State.Prompt_Last));
      Put (Terminal, Line_Of (State));
      Back (Terminal, Last_Of (State) - Cursor_Of (State));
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
      if Position < Cursor_Of (State) then
         Back (Terminal, Cursor_Of (State) - Position);
      else
         Put (Terminal, Line_Of (State) (Cursor_Of (State) + 1 .. Position));
      end if;
      Lines.Move_To (State.Edited, Position);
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

   ------------
   -- Recall --
   ------------

   procedure Recall
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Position : Positive)
   is
   begin
      State.Position := Position;
      if Position > State.History.Count then
         declare
            Typed : constant String :=
                      State.History.Typed (1 .. State.History.Typed_Last);
         begin
            Show_Prompt (Terminal, State, Typed, Typed'Length);
         end;
      else
         declare
            Line : constant String := History_Line (State.History, Position);
         begin
            Show_Prompt (Terminal, State, Line, Line'Length);
         end;
      end if;
   end Recall;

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

      while Start + Same < Cursor_Of (State)
        and then Same < Text'Length
        and then Line_Of (State) (Start + Same + 1) = Text (Text'First + Same)
      loop
         Same := Same + 1;
      end loop;

      Delete (Terminal, State, Start + Same,
              Cursor_Of (State) - (Start + Same));
      Insert (Terminal, State, Text (Text'First + Same .. Text'Last));
   end Replace_Word;

   ---------
   -- Run --
   ---------

   procedure Run
     (Terminal    : in out Terminal_Class;
      Interpreter : in out Interpreter_Class;
      Interrupt   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      use all type Interpreters.Execute_Result;
      State   : Editor_State;
      In_Form : Boolean := False;
      Action  : Key_Action;
      Result  : Interpreters.Execute_Result;
   begin
      State.History := new History_Store;

      loop
         declare
            Prompt : constant String := Interpreter.Prompt;
         begin
            State.Prompt_Last := Natural'Min (Prompt'Length,
                                              Max_Prompt_Length);
            State.Prompt (1 .. State.Prompt_Last) :=
              Prompt (Prompt'First .. Prompt'First + State.Prompt_Last - 1);
         end;
         Put (Terminal, State.Prompt (1 .. State.Prompt_Last));
         State.Lead_Length := State.Prompt_Last;
         Lines.Clear (State.Edited);
         State.Tabs := 0;
         State.Position := State.History.Count + 1;
         State.Searching := False;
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

         Move_To (Terminal, State, Last_Of (State));

         case Action is
            when Keep_Reading =>
               null;

            when Run_Line =>
               Put (Terminal, (1 => LF));
               Add_To_History (State.History, Line_Of (State));
               Result :=
                 Execute (Terminal, Interpreter, Line_Of (State), Interrupt);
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
               Result := Execute (Terminal, Interpreter, "", Interrupt);
               exit when Result = Finished;
               In_Form := Result = More;
         end case;
      end loop;

      Free (State.History);
      Terminal.Enable_Line_Editing;
      Terminal.Enable_Echo;
   end Run;

   -----------------
   -- Search_Edit --
   -----------------

   procedure Search_Edit
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Key      : Rose.Words.Word;
      Handled  : out Boolean)
   is
      Newest : constant Natural := State.History.Count;

      procedure Show_Found;
      --  Show the search, and the line that was found, if one was.

      ----------------
      -- Show_Found --
      ----------------

      procedure Show_Found is
      begin
         if State.Found > 0 and then not State.Failed then
            declare
               Line : constant String :=
                        History_Line (State.History, State.Found);
            begin
               Show (Terminal, State, Search_Lead (State),
                     Line, Line'Length);
            end;
         else
            Show (Terminal, State, Search_Lead (State),
                  Line_Of (State), Cursor_Of (State));
         end if;
      end Show_Found;

   begin
      Handled := True;

      if Key in 32 .. 126 then
         if State.Search_Last < Max_Search_Length then
            State.Search_Last := State.Search_Last + 1;
            State.Search (State.Search_Last) := Character'Val (Key);
            declare
               Match : constant Natural :=
                         Find_Match (State,
                                     (if State.Found > 0 then State.Found
                                      else Newest));
            begin
               State.Failed := Match = 0;
               if Match > 0 then
                  State.Found := Match;
               end if;
            end;
            Show_Found;
         end if;

      elsif Key = Backspace or else Key = DEL then
         if State.Search_Last > 0 then
            State.Search_Last := State.Search_Last - 1;
            if State.Search_Last = 0 then
               State.Found := 0;
               State.Failed := False;
               Show (Terminal, State, Search_Lead (State),
                     State.History.Before (1 .. State.History.Before_Last),
                     State.Before_Cursor);
            else
               State.Found := Find_Match (State, Newest);
               State.Failed := State.Found = 0;
               Show_Found;
            end if;
         end if;

      elsif Key = Ctrl_R then
         if State.Search_Last > 0 then
            declare
               Match : constant Natural :=
                         Find_Match (State,
                                     (if State.Found > 0 then State.Found - 1
                                      else Newest));
            begin
               State.Failed := Match = 0;
               if Match > 0 then
                  State.Found := Match;
               end if;
            end;
            Show_Found;
         end if;

      elsif Key = Ctrl_G or else Key = Escape then
         State.Searching := False;
         Show_Prompt (Terminal, State,
                      State.History.Before (1 .. State.History.Before_Last),
                      State.Before_Cursor);

      else
         End_Search (Terminal, State);
         Handled := False;
      end if;
   end Search_Edit;

   -----------------
   -- Search_Lead --
   -----------------

   function Search_Lead (State : Editor_State) return String is
   begin
      return (if State.Failed then "(no match) '" else "(search) '")
        & State.Search (1 .. State.Search_Last) & "': ";
   end Search_Lead;

   ----------
   -- Show --
   ----------

   procedure Show
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Lead     : String;
      Text     : String;
      Cursor   : Natural)
   is
      Shown  : constant Natural := State.Lead_Length + Last_Of (State);
      Length : constant Natural := Lead'Length + Text'Length;
      Blanks : constant Natural :=
                 (if Shown > Length then Shown - Length else 0);
   begin
      Back (Terminal, State.Lead_Length + Cursor_Of (State));
      Put (Terminal, Lead & Text & (1 .. Blanks => ' '));
      Back (Terminal, Blanks + Text'Length - Cursor);
      Lines.Set (State.Edited, Text, Cursor);
      State.Lead_Length := Lead'Length;
   end Show;

   -----------------
   -- Show_Prompt --
   -----------------

   procedure Show_Prompt
     (Terminal : in out Terminal_Class;
      State    : in out Editor_State;
      Text     : String;
      Cursor   : Natural)
   is
   begin
      Show (Terminal, State, State.Prompt (1 .. State.Prompt_Last),
            Text, Cursor);
   end Show_Prompt;

end Rose.Line_Editors;
