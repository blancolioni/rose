with Rose.Capabilities;

package Scheme_Server is

   --  The scheme command's machine, Raven's (#1037), and the loop that
   --  serves it as a Commands.Interpreter (ADR 0063; #1577, #1632). They
   --  are here, and not in the command's procedure, because they outlive
   --  the launch call: scheme completes with its interpreter, and then
   --  serves it until the bank it runs in is destroyed.
   --
   --  The machine lives in this process's heap, which Rose's checkpoints
   --  keep, so what is defined in a scheme left running survives a
   --  restart.

   procedure Start
     (Heap       : Positive;
      Step_Limit : Natural;
      Quiet      : Boolean);
   --  Make the machine, of Heap cells, and import the standard libraries.
   --  A form that takes more than Step_Limit of the machine's steps is
   --  stopped; 0 is no limit. With Quiet, no value is written, and what
   --  goes wrong goes to standard error. Fails with Command_Failed if the
   --  libraries don't load.

   procedure Run_Script;
   --  Give the lines of standard input to the interpreter, through the
   --  script front end (#1575), with what they write going to standard
   --  output, and then close the machine. A form that fails doesn't stop
   --  the rest. Fails with Command_Failed if the input ends inside a form,
   --  or has a line that is too long.

   function Create_Server return Rose.Capabilities.Capability;
   --  Make the interpreter, and return its cap, which scheme completes
   --  with.

   procedure Start_Server;
   --  Serve the interpreter, until scheme's bank is destroyed. Returns at
   --  once if Create_Server wasn't called, as with QUIET.

end Scheme_Server;
