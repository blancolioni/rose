--  The scheme command (#1037): a read-eval-print loop in Raven, the
--  Scheme machine of blancolioni/raven, which src/library/raven builds
--  for the userland run-time system (#1510).
--
--  The loop is a Commands.Interpreter (ADR 0063, #1577). Scheme makes the
--  machine, completes with the interpreter, and then serves it, in
--  Scheme_Server, for a front end: prompt at the console, which petal
--  starts with it (#1632), or script. With QUIET, the script front end
--  gives it the lines of standard input in this process instead, for a
--  program piped into it (#1575), and scheme completes with no
--  interpreter when they have run.

with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Wide_Wide_Text_IO;

with Raven;

with Rose.Command_Line;

with Scheme_Server;

procedure Rose.Core.Scheme
  (Raven_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Heap          : Natural := 1048576;
   Step_Limit    : Natural := 10000000;
   Quiet         : Boolean := False;
   Interpreter   : out Rose.Capabilities.Capability)
is
   pragma Unreferenced (Raven_Library);
   --  The run-time system reaches the role itself, as
   --  //library/language-raven, where Rose's Raven.Paths finds the
   --  Scheme libraries (#1524, ADR 0062). The command declares it so
   --  that petal gives it.

   function Decode (S : String) return Wide_Wide_String
     renames Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Decode;

begin
   Interpreter := Rose.Capabilities.Null_Capability;

   if Heap = 0 then
      raise Rose.Command_Line.Command_Failed
        with "the heap needs at least one cell";
   end if;

   Scheme_Server.Start (Heap, Step_Limit, Quiet);

   if Quiet then
      Scheme_Server.Run_Script;
   else
      Ada.Wide_Wide_Text_IO.Put_Line
        (Decode (Raven.Version_String & ", heap of" & Heap'Image
                 & " cells"));
      Ada.Wide_Wide_Text_IO.Flush;
      Interpreter := Scheme_Server.Create_Server;
   end if;
end Rose.Core.Scheme;
