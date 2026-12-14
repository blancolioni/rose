with Ada.Command_Line;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Script_Runners;

with Line_Editor_Fakes; use Line_Editor_Fakes;

procedure Test_Script_Runner is

   --  The tests of the script front end (#1575, ADR 0063), on the host:
   --  each runs a text through Rose.Script_Runners.Run, with a fake
   --  reader, writer and interpreter, and checks the lines that ran, the
   --  outcome, and what was written.

   use Ada.Strings.Unbounded;
   use all type Rose.Script_Runners.Run_Outcome;

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Condition : Boolean; Name : String);

   function Lines (Items : String) return Line_Vectors.Vector;
   --  The lines in Items, which are separated by '|'.

   procedure Ran
     (Interpreter : Fake_Interpreter;
      Items       : String;
      Name        : String);
   --  Check that Interpreter ran the lines in Items.

   function Run
     (Text        : String;
      Interpreter : in out Fake_Interpreter;
      Output      : in out Fake_Terminal;
      Options     : Rose.Script_Runners.Run_Options := (others => <>);
      Chunk       : Positive := 1024)
      return Rose.Script_Runners.Run_Result;
   --  Run Text, read Chunk bytes at a time.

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

   ---------
   -- Ran --
   ---------

   procedure Ran
     (Interpreter : Fake_Interpreter;
      Items       : String;
      Name        : String)
   is
      use type Line_Vectors.Vector;
   begin
      Check (Interpreter.Executed = Lines (Items), Name);
      if Interpreter.Executed /= Lines (Items) then
         for Line of Interpreter.Executed loop
            Ada.Text_IO.Put_Line ("   ran [" & Line & "]");
         end loop;
      end if;
   end Ran;

   ---------
   -- Run --
   ---------

   function Run
     (Text        : String;
      Interpreter : in out Fake_Interpreter;
      Output      : in out Fake_Terminal;
      Options     : Rose.Script_Runners.Run_Options := (others => <>);
      Chunk       : Positive := 1024)
      return Rose.Script_Runners.Run_Result
   is
      Input : Fake_Reader;
   begin
      Input.Text := To_Unbounded_String (Text);
      Input.Chunk := Chunk;
      return Rose.Script_Runners.Run (Input, Output, Interpreter, Options);
   end Run;

begin

   --  Lines, and the end of the input.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & LF & "b" & LF, I, O);
   begin
      Ran (I, "a|b|", "each line runs, then an empty line at the end");
      Check (R.Outcome = Completed and then R.Lines = 2, "two lines");
      Check (I.Ended, "the end of the input is End_Of_Input");
      Check (To_String (O.Output) = "ran a" & LF & "ran b" & LF,
             "what the lines write goes to the output");
   end;

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result := Run ("", I, O);
   begin
      Ran (I, "", "no input runs only the empty line");
      Check (R.Outcome = Completed and then R.Lines = 0, "no lines");
   end;

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & CR & LF & LF & "b", I, O);
   begin
      Ran (I, "a||b|",
           "CR before LF, a blank line, and a last line with no LF");
      Check (R.Lines = 3, "three lines");
   end;

   --  Forms.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("more" & LF & "end" & LF & "x" & LF, I, O);
   begin
      Ran (I, "more|end|x|", "a form over two lines");
      Check (R.Outcome = Completed, "a finished form completes");
      Check (I.Discards = 0, "a finished form isn't discarded");
   end;

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("x" & LF & "more" & LF, I, O);
   begin
      Check (R.Outcome = Unfinished_Form and then R.Line = 2,
             "the input ends inside a form");
      Check (I.Discards = 1, "an unfinished form is discarded");
      Check (I.Ended, "an unfinished form still ends the input");
   end;

   --  Lines that fail.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & LF & "fail" & LF & "b" & LF, I, O);
   begin
      Ran (I, "a|fail|", "a line that fails stops the run");
      Check (R.Outcome = Line_Failed and then R.Line = 2,
             "the failing line's number");
      Check (R.Failures = 1 and then R.First_Failure = 2,
             "one failure, on line 2");
   end;

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("fail" & LF & "a" & LF & "fail" & LF & "b" & LF, I, O,
                 (Keep_Going => True, Show_Prompts => False));
   begin
      Ran (I, "fail|a|fail|b|", "Keep_Going goes on after a failure");
      Check (R.Outcome = Completed, "Keep_Going completes");
      Check (R.Failures = 2 and then R.First_Failure = 1,
             "Keep_Going counts the failures");
   end;

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & LF & "interrupt" & LF & "b" & LF, I, O,
                 (Keep_Going => True, Show_Prompts => False));
   begin
      Ran (I, "a|interrupt|", "an interrupted line stops the run");
      Check (R.Outcome = Line_Interrupted and then R.Line = 2,
             "an interrupted line stops even with Keep_Going");
   end;

   --  The interpreter finishes before the input does.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & LF & "quit" & LF & "b" & LF, I, O);
   begin
      Ran (I, "a|quit", "Finished stops the run");
      Check (R.Outcome = Completed, "Finished completes");
      Check (not I.Ended, "Finished needs no End_Of_Input");
   end;

   --  The longest line.

   declare
      I    : Fake_Interpreter;
      O    : Fake_Terminal;
      Long : constant String
        (1 .. Rose.Script_Runners.Max_Line_Length) := (others => 'x');
      R    : constant Rose.Script_Runners.Run_Result :=
               Run (Long & LF & Long & "y" & LF & "b" & LF, I, O);
   begin
      Ran (I, Long & "|", "a line that is too long isn't run");
      Check (R.Outcome = Line_Too_Long and then R.Line = 2,
             "the line that is too long");
   end;

   --  A stream that gives a byte at a time.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("abc" & LF & "more" & LF & "end" & LF, I, O, Chunk => 1);
   begin
      Ran (I, "abc|more|end|", "a byte at a time");
      Check (R.Outcome = Completed and then R.Lines = 3,
             "a byte at a time completes");
   end;

   --  A transcript, with the prompts.

   declare
      I : Fake_Interpreter;
      O : Fake_Terminal;
      R : constant Rose.Script_Runners.Run_Result :=
            Run ("a" & LF & "more" & LF & "end" & LF, I, O,
                 (Keep_Going => False, Show_Prompts => True));
      Expected : constant String :=
                   "> a" & LF & "ran a" & LF
                   & "> more" & LF
                   & "... end" & LF & "ran end" & LF;
   begin
      Check (R.Outcome = Completed, "a transcript completes");
      Check (To_String (O.Output) = Expected,
             "a transcript has the prompts and the lines");
      if To_String (O.Output) /= Expected then
         Ada.Text_IO.Put_Line ("   wrote [" & To_String (O.Output) & "]");
      end if;
   end;

   Ada.Text_IO.Put_Line
     (Ada.Strings.Fixed.Trim (Natural'Image (Checks - Failures),
                              Ada.Strings.Left)
      & " of"
      & Natural'Image (Checks) & " script runner checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Script_Runner;
