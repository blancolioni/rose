with Rose.Capabilities;
with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Screens.Terminal;

package Rose.Line_Editors is

   --  The terminal front end (ADR 0063, #1554): reads lines at a
   --  terminal, with editing and completion, and gives each one to an
   --  interpreter, which runs it.
   --
   --  It shows the interpreter's prompt, turns the terminal's line editing
   --  off, and reads keys with Read_Key, echoing and editing the line
   --  itself. A character that is typed goes in at the cursor, and the
   --  keys that edit are:
   --
   --    Return     runs the whole line, wherever the cursor is: line
   --               editing and echo are turned back on, and the line goes
   --               to the interpreter's Execute, with the terminal as its
   --               output. While it runs, the interpreter, or the command
   --               it runs, can use the terminal, and the front end reads
   --               nothing.
   --    Left       moves the cursor back a character, and Right forward.
   --    Home       moves the cursor to the start of the line, as Ctrl-A
   --               does, and End to its end, as Ctrl-E does (#1556).
   --    Up         shows the line before in the history, as Ctrl-P does,
   --               and Down the line after, as Ctrl-N does (#1557).
   --               Down from the newest brings back the line that was
   --               being typed when Up was first pressed.
   --    Ctrl-R     searches back through the history (below).
   --    Backspace  deletes the character before the cursor (DEL does the
   --               same), and Delete the one under it.
   --    Ctrl-U     deletes from the start of the line to the cursor.
   --    Ctrl-W     deletes the word before the cursor, and the spaces
   --               after it.
   --    Ctrl-C     throws the line away, and tells the interpreter to
   --               Discard a form that isn't finished.
   --    Ctrl-D     on an empty line, ends the input (ADR 0011): it calls
   --               End_Of_Input, then Execute with an empty line, which
   --               returns Finished if the interpreter is done.
   --    Tab        completes the word before the cursor (below).
   --
   --  The rest of the line is drawn again after each change, from the
   --  cursor on, with text and backspaces only, so a line longer than the
   --  screen is wide wraps and is edited like any other.
   --
   --  Only printable ASCII is put in the line, until the console is a
   --  stream of code points (#140), so the cursor moves a byte at a time.
   --  The other named keys are ignored, as are keys typed with Alt.
   --
   --  Completion asks the interpreter for the candidates for the word
   --  before the cursor, and leaves the rest of the line after it. One
   --  candidate replaces the word, followed by its suffix. Several
   --  extend the word to their longest common prefix, and a second Tab
   --  that can't extend it lists them under the line, then shows the
   --  prompt and the line again. None does nothing.
   --
   --  When Execute returns More, the next prompt is the interpreter's
   --  continuation prompt, and the front end knows nothing of why.
   --
   --  The history (#1557) is the front end's, not the interpreter's
   --  (ADR 0063): each line that Return runs is added to it, unless it
   --  is empty or the same as the line before, so a form is kept as the
   --  lines it was typed as. A line that is recalled and changed is run
   --  as changed, and the history keeps the line as it was. The history
   --  is in the front end's memory, so it is kept through a checkpoint
   --  and a restore, and lost when Run returns.
   --
   --  Ctrl-R shows "(search) '': " in place of the prompt. Each character
   --  typed is added to the text searched for, and the newest line that
   --  has the text is shown; "(no match)" shows that none has, and leaves
   --  the line that was shown. Backspace takes a character off the text,
   --  Ctrl-R finds the next older line with it, Ctrl-G or Escape gives up
   --  and shows the prompt and the line as they were, and Return runs
   --  the line that was found. Any other key keeps that line, shows the
   --  prompt again, and then edits it as usual.

   Max_Line_Length : constant := 2000;
   --  The longest line that can be typed: a call carries at most 4096
   --  bytes (#1347), with room for the rest of the call.

   Max_History_Lines  : constant := 500;
   History_Characters : constant := 32_768;
   --  The most lines that the history keeps, and the most characters in
   --  them all. When either is reached, the oldest lines are dropped.

   procedure Run
     (Terminal    : in out
        Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
      Interpreter : in out
        Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
      Interrupt   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability);
   --  Read lines at Terminal and run them with Interpreter, until Execute
   --  returns Finished. Line editing and echo are on when it returns, and
   --  the attributes off.
   --
   --  Interrupt, unless it is the null cap, is the signal cap for the
   --  Interrupt of the process that serves Interpreter. It is the
   --  terminal's interrupt while each line runs, and none is set while a
   --  line is read, so that Ctrl-C interrupts a line that runs, and
   --  throws away one that is typed (#1579). With the null cap, the
   --  terminal's interrupt is left as it is.

end Rose.Line_Editors;
