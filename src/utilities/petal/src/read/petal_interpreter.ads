with Rose.Capabilities;

package Petal_Interpreter is

   --  Petal's Commands.Interpreter (ADR 0063, section 4; #791, #1576): a
   --  front end, such as prompt at the console, sends petal a command line
   --  at a time, and petal runs it as it ran a line it read itself.
   --
   --  It isn't a child of Petal: the generated main, a child of
   --  Rose.Core, calls Start_Server, and there Petal names the command.

   --  Petal serves two objects of the interface (ADR 0063, section 8;
   --  #1720): its interpreter, for its front end, and a second one for
   --  the commands with the Interpreter_Service role, such as a toolbar
   --  button. The second runs a line only if it runs in the background,
   --  so that no command reads the console beside the front end, and
   --  takes logout as sign-out, which ends the session signed in at the
   --  console. Both are made the first time either is needed.

   function Create_Server return Rose.Capabilities.Capability;
   --  Make petal's interpreter, and return its cap, which petal's launch
   --  completes with when petal is interactive.

   function Command_Interpreter_Cap return Rose.Capabilities.Capability;
   --  The cap of the second object, for a command with the
   --  Interpreter_Service role. The cap is petal's: the launch call gives
   --  the command a copy.

   procedure Serve_While_Jobs;
   --  Serve the interpreter's calls and the jobs' ends until no job is
   --  left, if a command was given the interpreter: for petal that isn't
   --  interactive, such as the petal of a display start script, whose
   --  buttons send it lines (#1716). Returns at once if none was.

   procedure Start_Server;
   --  Run the interpreter's lines, which petal's server task receives
   --  (Petal.Serving), until the session's bank ends petal. Returns at
   --  once if Create_Server wasn't called, as when petal isn't
   --  interactive (#1327).

end Petal_Interpreter;
