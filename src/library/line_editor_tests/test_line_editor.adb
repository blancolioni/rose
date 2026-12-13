with Ada.Command_Line;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Keys;
with Rose.Line_Editors;

with Line_Editor_Fakes; use Line_Editor_Fakes;

procedure Test_Line_Editor is

   --  The tests of the terminal front end's editing (#1554, ADR 0063), on
   --  the host: each plays keys into Rose.Line_Editors.Run, with a fake
   --  terminal and interpreter, and checks the lines that were run and
   --  what was drawn.

   use Ada.Strings.Unbounded;

   BS  : constant Character := Character'Val (8);
   LF  : constant Character := Character'Val (10);

   Tab    : constant String := (1 => Character'Val (9));
   Enter  : constant String := (1 => LF);
   Back   : constant String := (1 => BS);
   Ctrl_A : constant String := (1 => Character'Val (1));
   Ctrl_C : constant String := (1 => Character'Val (3));
   Ctrl_D : constant String := (1 => Character'Val (4));
   Ctrl_E : constant String := (1 => Character'Val (5));
   Ctrl_G : constant String := (1 => Character'Val (7));
   Ctrl_N : constant String := (1 => Character'Val (14));
   Ctrl_P : constant String := (1 => Character'Val (16));
   Ctrl_R : constant String := (1 => Character'Val (18));
   Esc    : constant String := (1 => Character'Val (27));
   Ctrl_U : constant String := (1 => Character'Val (21));
   Ctrl_W : constant String := (1 => Character'Val (23));

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Condition : Boolean; Name : String);

   function Drawn (Terminal : Fake_Terminal; Text : String) return Boolean
   is (Ada.Strings.Fixed.Index (To_String (Terminal.Output), Text) > 0);

   procedure Play
     (Terminal : in out Fake_Terminal;
      Keys     : String);
   --  Add the characters of Keys to the keys that the terminal plays.

   procedure Play_Key
     (Terminal  : in out Fake_Terminal;
      Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers);

   procedure Play_Keys
     (Terminal : in out Fake_Terminal;
      Key      : Rose.Keys.Key_Code;
      Count    : Positive);
   --  Play a named key Count times.

   procedure Ran
     (Interpreter : Fake_Interpreter;
      Lines       : Line_Vectors.Vector;
      Name        : String);
   --  Check that Interpreter ran Lines, then the empty line that Ctrl-D
   --  sends at the end.

   procedure Run
     (Terminal    : in out Fake_Terminal;
      Interpreter : in out Fake_Interpreter);

   procedure Shows
     (Terminal : Fake_Terminal;
      Row      : Natural;
      Text     : String;
      Name     : String);
   --  Check that a row of the terminal's screen shows Text.

   function Lines (Items : String) return Line_Vectors.Vector;
   --  The lines in Items, which are separated by '|'.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Name : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   -----------
   -- Lines --
   -----------

   function Lines (Items : String) return Line_Vectors.Vector is
      Result : Line_Vectors.Vector;
      Start  : Positive := Items'First;
   begin
      for I in Items'Range loop
         if Items (I) = '|' then
            Result.Append (Items (Start .. I - 1));
            Start := I + 1;
         end if;
      end loop;
      Result.Append (Items (Start .. Items'Last));
      return Result;
   end Lines;

   ----------
   -- Play --
   ----------

   procedure Play
     (Terminal : in out Fake_Terminal;
      Keys     : String)
   is
   begin
      for Ch of Keys loop
         Terminal.Keys.Append (Character'Pos (Ch));
      end loop;
   end Play;

   --------------
   -- Play_Key --
   --------------

   procedure Play_Key
     (Terminal  : in out Fake_Terminal;
      Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers)
   is
   begin
      Terminal.Keys.Append (Rose.Keys.Pack (Key, Modifiers));
   end Play_Key;

   ---------------
   -- Play_Keys --
   ---------------

   procedure Play_Keys
     (Terminal : in out Fake_Terminal;
      Key      : Rose.Keys.Key_Code;
      Count    : Positive)
   is
   begin
      for I in 1 .. Count loop
         Play_Key (Terminal, Key);
      end loop;
   end Play_Keys;

   ---------
   -- Ran --
   ---------

   procedure Ran
     (Interpreter : Fake_Interpreter;
      Lines       : Line_Vectors.Vector;
      Name        : String)
   is
      use type Line_Vectors.Vector;
      Expected : Line_Vectors.Vector := Lines;
   begin
      Expected.Append ("");
      Check (Interpreter.Executed = Expected, Name);
      if Interpreter.Executed /= Expected then
         for Line of Interpreter.Executed loop
            Ada.Text_IO.Put_Line ("   ran [" & Line & "]");
         end loop;
      end if;
   end Ran;

   ---------
   -- Run --
   ---------

   procedure Run
     (Terminal    : in out Fake_Terminal;
      Interpreter : in out Fake_Interpreter)
   is
   begin
      Rose.Line_Editors.Run (Terminal, Interpreter);
      Check (not Terminal.Read_While_Edit, "keys are read with editing off");
      Check (Terminal.Editing and then Terminal.Echo,
             "editing and echo are on at the end");
   end Run;

   -----------
   -- Shows --
   -----------

   procedure Shows
     (Terminal : Fake_Terminal;
      Row      : Natural;
      Text     : String;
      Name     : String)
   is
      Shown : constant String := Screen_Row (Terminal, Row);
   begin
      Check (Shown = Text, Name);
      if Shown /= Text then
         Ada.Text_IO.Put_Line ("   row" & Natural'Image (Row)
                               & " shows [" & Shown & "]");
      end if;
   end Shows;

begin

   --  Completion with one match: the word and its suffix.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ba" & Tab & Enter);
      Run (T, I);
      Ran (I, Lines ("banana "), "one match");
      Check (I.Editing_At_Run, "line editing is on while a line runs");
      Check (Drawn (T, "> banana " & LF & "ran banana "), "one match drawn");
   end;

   --  A directory's suffix.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ls do" & Tab & Enter);
      Run (T, I);
      Ran (I, Lines ("ls docs/"), "a directory's suffix");
   end;

   --  Several matches: the longest common prefix, then a list.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "a" & Tab & Enter);
      Run (T, I);
      Ran (I, Lines ("apple"), "several matches extend to their prefix");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "apple" & Tab & Tab & Ctrl_U & "x" & Enter);
      Run (T, I);
      Ran (I, Lines ("x"), "a list doesn't change the line");
      Check (Drawn (T, "> apple" & LF & "apple   applet" & LF & "> apple"),
             "a second Tab lists the matches, then the line again");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "apple" & Tab & Enter);
      Run (T, I);
      Check (not Drawn (T, "applet"), "a first Tab doesn't list");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      T.Columns := 12;
      Play (T, "apple" & Tab & Tab & Enter);
      Run (T, I);
      Check (Drawn (T, LF & "apple" & LF & "applet" & LF),
             "a narrow screen lists one match to a row");
   end;

   --  No match: nothing happens.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "zz" & Tab & Tab & Enter);
      Run (T, I);
      Ran (I, Lines ("zz"), "no match");
      Check (Drawn (T, "> zz" & LF & "ran zz"), "no match draws nothing");
   end;

   --  Editing keys.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abc" & Back & "d" & Enter);
      Run (T, I);
      Ran (I, Lines ("abd"), "Backspace");
      Check (Drawn (T, "abc" & BS & ' ' & BS & 'd'), "Backspace rubs out");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, Back & "a" & Character'Val (127) & "b" & Enter);
      Run (T, I);
      Ran (I, Lines ("b"), "Delete, and Backspace on an empty line");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abc" & Ctrl_U & "x" & Enter);
      Run (T, I);
      Ran (I, Lines ("x"), "Ctrl-U");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "one two  " & Ctrl_W & "three" & Enter);
      Run (T, I);
      Ran (I, Lines ("one three"), "Ctrl-W");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "a");
      Play_Key (T, Rose.Keys.Up);
      Play_Key (T, Character'Pos ('x'), Rose.Keys.Alt);
      Play_Key (T, Character'Pos ('y'), Rose.Keys.Control);
      Play (T, "b" & Enter);
      Run (T, I);
      Ran (I, Lines ("ab"), "named keys, Alt and Ctrl keys are ignored");
   end;

   --  Editing within the line (#1556). Each checks the line that ran,
   --  and that the screen shows it, so that what was drawn as it was
   --  edited is the line.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ac");
      Play_Key (T, Rose.Keys.Left);
      Play (T, "b" & Enter);
      Run (T, I);
      Ran (I, Lines ("abc"), "typing in the middle of the line");
      Shows (T, 0, "> abc", "typing in the middle of the line is drawn");
      Shows (T, 1, "ran abc", "Return in the middle runs after the line");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "bc");
      Play_Key (T, Rose.Keys.Home);
      Play (T, "a");
      Play_Key (T, Rose.Keys.End_Key);
      Play (T, "d" & Enter);
      Run (T, I);
      Ran (I, Lines ("abcd"), "Home and End");
      Shows (T, 0, "> abcd", "Home and End drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "bc" & Ctrl_A & "a" & Ctrl_E & "d" & Enter);
      Run (T, I);
      Ran (I, Lines ("abcd"), "Ctrl-A and Ctrl-E");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ab");
      Play_Keys (T, Rose.Keys.Left, 3);
      Play (T, "x");
      Play_Keys (T, Rose.Keys.Right, 4);
      Play (T, "y" & Enter);
      Run (T, I);
      Ran (I, Lines ("xaby"), "Left and Right stop at the ends");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abxc");
      Play_Key (T, Rose.Keys.Left);
      Play (T, Back & Enter);
      Run (T, I);
      Ran (I, Lines ("abc"), "Backspace in the middle");
      Shows (T, 0, "> abc", "Backspace in the middle drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abxc");
      Play_Keys (T, Rose.Keys.Left, 2);
      Play_Key (T, Rose.Keys.Delete);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("abc"), "Delete");
      Shows (T, 0, "> abc", "Delete drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ab");
      Play_Key (T, Rose.Keys.Delete);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("ab"), "Delete at the end");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abcdef");
      Play_Keys (T, Rose.Keys.Left, 2);
      Play (T, Ctrl_U & Enter);
      Run (T, I);
      Ran (I, Lines ("ef"), "Ctrl-U in the middle");
      Shows (T, 0, "> ef", "Ctrl-U in the middle drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "one two three");
      Play_Keys (T, Rose.Keys.Left, 5);
      Play (T, Ctrl_W & Enter);
      Run (T, I);
      Ran (I, Lines ("one three"), "Ctrl-W in the middle");
      Shows (T, 0, "> one three", "Ctrl-W in the middle drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ba x");
      Play_Keys (T, Rose.Keys.Left, 2);
      Play (T, Tab & Enter);
      Run (T, I);
      Ran (I, Lines ("banana  x"), "Tab in the middle");
      Shows (T, 0, "> banana  x", "Tab in the middle drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "apple x");
      Play_Keys (T, Rose.Keys.Left, 2);
      Play (T, Tab & Tab & "t" & Enter);
      Run (T, I);
      Ran (I, Lines ("applet x"), "a list in the middle");
      Shows (T, 1, "apple   applet", "a list in the middle is below the line");
      Shows (T, 2, "> applet x", "the cursor is back after a list");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abc");
      Play_Key (T, Rose.Keys.Home);
      Play (T, Ctrl_C & "d" & Enter);
      Run (T, I);
      Shows (T, 0, "> abc^C", "Ctrl-C in the middle goes after the line");
   end;

   --  A line that wraps, on a screen 10 columns wide: the prompt and
   --  eight characters fill the first row.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      T.Columns := 10;
      Play (T, "abcdefghijklmn");
      Play_Key (T, Rose.Keys.Home);
      Play (T, "XY");
      Play_Keys (T, Rose.Keys.Left, 2);
      Play_Keys (T, Rose.Keys.Right, 8);
      Play_Key (T, Rose.Keys.Delete);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("XYabcdefhijklmn"), "editing a line that wraps");
      Shows (T, 0, "> XYabcdef", "a wrapped line's first row");
      Shows (T, 1, "hijklmn", "a wrapped line's second row");
      Shows (T, 2, "ran XYabcd", "a wrapped line runs below it");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      T.Columns := 10;
      Play (T, "abcdefgh");
      Play_Key (T, Rose.Keys.Left);
      Play (T, Back);
      Play_Key (T, Rose.Keys.Home);
      Play (T, "XY");
      Play_Key (T, Rose.Keys.End_Key);
      Play (T, "z" & Enter);
      Run (T, I);
      Ran (I, Lines ("XYabcdefhz"), "a line that fills a row");
      Shows (T, 0, "> XYabcdef", "a full row");
      Shows (T, 1, "hz", "the row after a full row");
   end;

   --  History (#1557).

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "one" & Enter & "two" & Enter);
      Play_Keys (T, Rose.Keys.Up, 2);
      Play (T, Enter & "thr");
      Play_Key (T, Rose.Keys.Up);
      Play_Key (T, Rose.Keys.Down);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("one|two|one|thr"), "Up and Down");
      Shows (T, 4, "> one", "a line from the history is drawn");
      Shows (T, 6, "> thr", "Down brings back the line being typed");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "one" & Enter & "two" & Enter
            & Ctrl_P & Ctrl_P & Ctrl_N & Enter);
      Run (T, I);
      Ran (I, Lines ("one|two|two"), "Ctrl-P and Ctrl-N");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "a" & Enter);
      Play_Keys (T, Rose.Keys.Up, 3);
      Play (T, Enter);
      Play_Key (T, Rose.Keys.Down);
      Play (T, "b" & Enter);
      Run (T, I);
      Ran (I, Lines ("a|a|b"), "Up and Down stop at the ends");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "a" & Enter & "a" & Enter & "b" & Enter & Enter
            & "zz" & Ctrl_C);
      Play_Keys (T, Rose.Keys.Up, 2);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("a|a|b||a"),
           "repeats, empty lines and lines thrown away aren't kept");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abc" & Enter);
      Play_Key (T, Rose.Keys.Up);
      Play (T, Back & "d" & Enter);
      Play_Keys (T, Rose.Keys.Up, 2);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("abc|abd|abc"),
           "changing a recalled line leaves the history");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "a long line" & Enter & "x");
      Play_Key (T, Rose.Keys.Up);
      Play_Key (T, Rose.Keys.Down);
      Play (T, Enter);
      Run (T, I);
      Shows (T, 2, "> x", "a shorter line rubs out a longer one");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "more" & Enter & "end" & Enter);
      Play_Keys (T, Rose.Keys.Up, 2);
      Play (T, Enter & "x" & Enter);
      Run (T, I);
      Ran (I, Lines ("more|end|more|x"),
           "a form is kept as its lines");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      for N in 1 .. Rose.Line_Editors.Max_History_Lines + 1 loop
         Play (T, "l" & Ada.Strings.Fixed.Trim (Natural'Image (N),
                                                 Ada.Strings.Left)
               & Enter);
      end loop;
      Play_Keys (T, Rose.Keys.Up, Rose.Line_Editors.Max_History_Lines + 5);
      Play (T, Enter);
      Run (T, I);
      Check (I.Executed (I.Executed.Last_Index - 1) = "l2",
             "a full history drops its oldest line");
   end;

   declare
      Length : constant := 1000;
      Count  : constant := 40;
      Kept   : constant := Rose.Line_Editors.History_Characters / Length;
      T      : Fake_Terminal;
      I      : Fake_Interpreter;
   begin
      for N in 1 .. Count loop
         declare
            Number : constant String := Natural'Image (N);
         begin
            Play (T, Number & (1 .. Length - Number'Length => 'x') & Enter);
         end;
      end loop;
      Play_Keys (T, Rose.Keys.Up, Count + 5);
      Play (T, Enter);
      Run (T, I);
      declare
         Oldest : constant String := I.Executed (I.Executed.Last_Index - 1);
         Number : constant String := Natural'Image (Count - Kept + 1);
      begin
         Check (Oldest'Length = Length
                and then Oldest (Oldest'First .. Oldest'First
                                                 + Number'Length) =
                         Number & "x",
                "a history full of characters drops its oldest lines");
      end;
   end;

   --  Searching the history.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "echo apple" & Enter & "ls docs" & Enter
            & "echo banana" & Enter
            & Ctrl_R & "echo" & Enter
            & Ctrl_R & "echo" & Ctrl_R & Enter
            & Ctrl_R & "a" & "p" & Enter);
      Run (T, I);
      Ran (I, Lines ("echo apple|ls docs|echo banana"
                     & "|echo banana|echo apple|echo apple"),
           "Ctrl-R finds, finds older, and narrows");
      Shows (T, 6, "> echo banana", "a line found is drawn after the prompt");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ls docs" & Enter & "x" & Ctrl_R & "zz" & Enter);
      Run (T, I);
      Ran (I, Lines ("ls docs|x"), "no match leaves the line");
      Check (Drawn (T, "(no match) 'zz': x"), "no match is shown");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "par" & Ctrl_R & "ls" & Ctrl_G & "t" & Enter
            & "ls docs" & Enter
            & "y" & Ctrl_R & "ls" & Esc & "z" & Enter);
      Run (T, I);
      Ran (I, Lines ("part|ls docs|yz"), "Ctrl-G and Escape give up");
      Check (Drawn (T, "(search) '': par"), "the search is shown");
      Shows (T, 0, "> part", "giving up shows the prompt again");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ls docs" & Enter & Ctrl_R & "lsx" & Back & Enter);
      Run (T, I);
      Ran (I, Lines ("ls docs|ls docs"), "Backspace widens a search");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ls docs" & Enter & Ctrl_R & "doc");
      Play_Key (T, Rose.Keys.Home);
      Play (T, "x" & Enter);
      Run (T, I);
      Ran (I, Lines ("ls docs|xls docs"),
           "another key keeps the line found and edits it");
      Shows (T, 2, "> xls docs", "a line found and edited is drawn");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "aa" & Enter & "bb" & Enter & "cc" & Enter
            & "new" & Ctrl_R & "b");
      Play_Key (T, Rose.Keys.Left);
      Play_Keys (T, Rose.Keys.Down, 2);
      Play (T, Enter);
      Run (T, I);
      Ran (I, Lines ("aa|bb|cc|new"),
           "Down after a search goes on from the line found");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      T.Columns := 20;
      Play (T, "echo banana" & Enter
            & Ctrl_R & "echo" & Ctrl_G & "x" & Enter);
      Run (T, I);
      Ran (I, Lines ("echo banana|x"), "a search that wraps");
      Shows (T, 2, "> x", "a search that wraps is rubbed out");
      Shows (T, 3, "ran x", "the row a search wrapped onto is rubbed out");
   end;

   --  Ctrl-C and Ctrl-D.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "abc" & Ctrl_C & "def" & Enter);
      Run (T, I);
      Ran (I, Lines ("def"), "Ctrl-C throws the line away");
      Check (Drawn (T, "> abc^C" & LF & "> def"), "Ctrl-C drawn");
      Check (I.Discards = 0, "Ctrl-C without a form discards nothing");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "ab" & Ctrl_D & "c" & Enter);
      Run (T, I);
      Ran (I, Lines ("abc"), "Ctrl-D in a line is ignored");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, Ctrl_D);
      Run (T, I);
      Check (Natural (I.Executed.Length) = 1
             and then I.Executed.First_Element = "",
             "Ctrl-D at once ends the input");
      Check (I.Ended, "Ctrl-D calls End_Of_Input");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "quit" & Enter & "never" & Enter);
      Run (T, I);
      Check (Natural (I.Executed.Length) = 1
             and then I.Executed.First_Element = "quit",
             "Finished ends the front end");
   end;

   --  Forms over several lines.

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "more" & Enter & "x" & Ctrl_C & "y" & Enter);
      Run (T, I);
      Ran (I, Lines ("more|y"), "Ctrl-C in a form");
      Check (I.Discards = 1, "Ctrl-C in a form discards it");
      Check (Drawn (T, "> more" & LF & "... x^C" & LF & "> y"),
             "the continuation prompt, then the prompt");
   end;

   declare
      T : Fake_Terminal;
      I : Fake_Interpreter;
   begin
      Play (T, "more" & Enter & "end" & Enter);
      Run (T, I);
      Ran (I, Lines ("more|end"), "a form over two lines");
      Check (I.Discards = 0, "a finished form isn't discarded");
   end;

   --  The longest line.

   declare
      T    : Fake_Terminal;
      I    : Fake_Interpreter;
      Long : constant String (1 .. Rose.Line_Editors.Max_Line_Length + 5) :=
               (others => 'x');
   begin
      Play (T, Long & Enter);
      Run (T, I);
      Check (I.Executed.First_Element'Length
               = Rose.Line_Editors.Max_Line_Length,
             "a line stops at the longest");
   end;

   Ada.Text_IO.Put_Line
     (Ada.Strings.Fixed.Trim (Natural'Image (Checks - Failures),
                              Ada.Strings.Left)
      & " of"
      & Natural'Image (Checks) & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Line_Editor;
