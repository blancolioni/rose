with Rose.Capabilities;

package Petal_Interpreter is

   --  Petal's Commands.Interpreter (ADR 0063, section 4; #791, #1576): a
   --  front end, such as prompt at the console, sends petal a command line
   --  at a time, and petal runs it as it ran a line it read itself.
   --
   --  It isn't a child of Petal: the generated main, a child of
   --  Rose.Core, calls Start_Server, and there Petal names the command.

   function Create_Server return Rose.Capabilities.Capability;
   --  Make petal's interpreter, and return its cap, which petal's launch
   --  completes with.

   procedure Start_Server;
   --  Serve the interpreter, until the session's bank ends petal. Returns
   --  at once if Create_Server wasn't called, as when petal isn't
   --  interactive (#1327).

end Petal_Interpreter;
