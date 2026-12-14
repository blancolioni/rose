with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;

package Rose.Script_Runners is

   --  The script front end (ADR 0063, #1575): sends the lines of a stream
   --  to an interpreter, which runs them, for scripts and tests, beside
   --  the terminal front end (Rose.Line_Editors).
   --
   --  It reads a line and gives it to the interpreter's Execute, with the
   --  output writer, with no editing, echo or completion. When Execute
   --  returns More, the next line is the rest of the form. At the end of
   --  the input, it calls End_Of_Input, then Execute with an empty line,
   --  as the terminal front end does for Ctrl-D, so that the interpreter
   --  can finish. It stops sooner if Execute returns Finished.
   --
   --  A line ends at a line feed, and a carriage return before the line
   --  feed is not part of it. The last line needn't end with a line feed.
   --
   --  A program runs it in-process, as scheme -q does on its standard
   --  input. A command that petal launches with an interpreter comes with
   --  #1632.

   Max_Line_Length : constant := 2000;
   --  The longest line: a call carries at most 4096 bytes (#1347), with
   --  room for the rest of the call. It is the terminal front end's too.

   type Run_Options is
      record
         Keep_Going   : Boolean := False;
         Show_Prompts : Boolean := False;
      end record;
   --  With Keep_Going, a line that fails doesn't stop the run. With
   --  Show_Prompts, the interpreter's prompt and the line are written
   --  before each line runs, as they would look at a terminal, for a
   --  test that compares what is written with a transcript.

   type Run_Outcome is
     (Completed,
      Line_Failed,
      Line_Interrupted,
      Line_Too_Long,
      Unfinished_Form);
   --  Completed: the input ended, or the interpreter said it was
   --  Finished, and no line stopped the run.
   --  Line_Failed: Execute returned Failed, without Keep_Going.
   --  Line_Interrupted: Execute returned Interrupted, which stops the run
   --  even with Keep_Going.
   --  Line_Too_Long: a line was longer than Max_Line_Length, and wasn't
   --  run.
   --  Unfinished_Form: the input ended inside a form, after a line for
   --  which Execute returned More. The form is discarded.

   type Run_Result is
      record
         Outcome       : Run_Outcome := Completed;
         Line          : Natural := 0;
         Lines         : Natural := 0;
         Failures      : Natural := 0;
         First_Failure : Natural := 0;
      end record;
   --  Line is the number of the line that the outcome is about, from 1:
   --  the line that failed, was interrupted or was too long, or the last
   --  line of the input, for an unfinished form. Lines is how many lines
   --  were read, Failures how many of them failed, and First_Failure the
   --  number of the first of those, or 0.

   function Run
     (Input       : in out
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Output      : in out
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Interpreter : in out
        Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
      Options     : Run_Options := (others => <>))
      return Run_Result;
   --  Run the lines of Input with Interpreter, which writes to Output.

end Rose.Script_Runners;
