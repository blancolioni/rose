--  The leander command (#1486): Leander, the Haskell compiler of
--  blancolioni/leander, with Skit, its combinator machine, which
--  src/library/leander builds for the userland run-time system (#1482).
--
--  This takes the place of Leander's own main, Leander.Driver, which reads
--  its options with wl_lib. On Rose the shell binds the options from this
--  command's signature, and this calls the entry points that the driver
--  calls: Leander.Run for an expression or a main, and Leander.Repl for
--  the read-eval-print loop.
--
--  The loop is a Commands.Interpreter (ADR 0063, #1578): a Leander.Repl
--  session runs each line, and the terminal front end, Rose.Line_Editors,
--  reads the lines at the console. Until sessions start an interpreter
--  and the front end apart (#1576), the front end runs here, and calls
--  the interpreter in this process.
--
--  Inside this procedure, Leander is its own name, so Leander's packages
--  are named from Standard.

with Ada.Streams;

with Leander.Images;
with Leander.Repl;
with Leander.Run;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Streams.Writer;
with Rose.Line_Editors;
with Rose.Paths;

procedure Language.Leander.Leander
  (Console         : in out
     Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
   Package_State   : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Package_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Expression      : String := "";
   Main            : String := "";
   Directory       : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Core            : Natural := 262144;
   Report          : Boolean := False)
is
   pragma Unreferenced (Package_State, Package_Library);
   --  The run-time system reaches the roles itself, as //state (ADR
   --  0060), where Leander finds its standard library (#1483), and
   --  //cache, where it keeps the images of the modules it compiles
   --  (#1571). The command declares them so that petal gives them.

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Writers renames Rose.Interfaces.Streams.Writer;
   package Repl renames Standard.Leander.Repl;

   type Writer_Output
     (Writer : not null access Writers.Writer_Object'Class)
   is limited new Repl.Output_Interface with null record;
   --  What a line prints, written to the writer Execute was given. Errors
   --  go there too: it is the only stream.

   overriding procedure Put
     (This  : in out Writer_Output;
      Text  : String;
      Error : Boolean);

   type Leander_Interpreter is
     limited new Interpreters.Interpreter_Object with
      record
         Session : Repl.Session;
      end record;

   overriding function Interpreter_Cap
     (Item : in out Leander_Interpreter)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);
   --  Called only in this process, until #1576.

   overriding function Execute
     (Item   : in out Leander_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result;

   overriding function Prompt
     (Item : in out Leander_Interpreter)
      return String
   is (Item.Session.Prompt);

   overriding function Complete
     (Item   : in out Leander_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural;

   overriding function Completion_Start
     (Item : in out Leander_Interpreter)
      return Natural
   is (Item.Session.Completion_Start);

   overriding function Candidate
     (Item  : in out Leander_Interpreter;
      Index : Positive)
      return String
   is (Item.Session.Completion (Index));

   overriding function Candidate_Suffix
     (Item  : in out Leander_Interpreter;
      Index : Positive)
      return String
   is (" ");

   overriding procedure Discard (Item : in out Leander_Interpreter) is null;
   --  Nothing to forget: a line is never part of a longer form until the
   --  REPL has declarations (blancolioni/leander#274).

   overriding procedure End_Of_Input (Item : in out Leander_Interpreter);

   procedure Use_Directory;
   --  Make Directory the current directory of Rose.Paths, with the view
   --  its type gives, so that the program's names, and Main, are resolved
   --  in it (ADR 0045 and 0056).

   procedure Fail (Message : String) with No_Return;

   --------------
   -- Complete --
   --------------

   overriding function Complete
     (Item   : in out Leander_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is
   begin
      Item.Session.Complete (Line, Cursor);
      return Item.Session.Completion_Count;
   end Complete;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Leander_Interpreter) is
   begin
      Item.Session.End_Of_Input;
   end End_Of_Input;

   -------------
   -- Execute --
   -------------

   overriding function Execute
     (Item   : in out Leander_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result
   is
      Writer : Writer_Output (Output'Unchecked_Access);
      Result : Repl.Line_Result;
   begin
      Item.Session.Execute (Line, Writer, Result);
      case Result is
         when Repl.Done =>
            return Interpreters.Done;
         when Repl.Failed =>
            return Interpreters.Failed;
         when Repl.Finished =>
            return Interpreters.Finished;
      end case;
   end Execute;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This  : in out Writer_Output;
      Text  : String;
      Error : Boolean)
   is
      pragma Unreferenced (Error);
      use Ada.Streams;
      Chunk : constant := 1024;
      --  A call carries at most 4096 bytes (#1347), and a value can be
      --  longer than that.
      First : Positive := Text'First;
   begin
      while First <= Text'Last loop
         declare
            Last   : constant Natural :=
                       Natural'Min (First + Chunk - 1, Text'Last);
            Buffer : Stream_Element_Array
                       (1 .. Stream_Element_Offset (Last - First + 1));
         begin
            for Index in First .. Last loop
               Buffer (Stream_Element_Offset (Index - First + 1)) :=
                 Character'Pos (Text (Index));
            end loop;
            This.Writer.Write (Buffer);
            First := Last + 1;
         end;
      end loop;
   end Put;

   -------------------
   -- Use_Directory --
   -------------------

   procedure Use_Directory is
      use Rose.Interfaces.Files.Writable_Directory;
   begin
      if Directory in Writable_Directory_Object'Class then
         Rose.Paths.Use_Role
           ("Files.Current_Writable_Directory",
            Writable_Directory_Object'Class (Directory)
              .Writable_Directory_Cap);
      else
         Rose.Paths.Use_Role
           ("Files.Current_Directory", Directory.Directory_Cap);
      end if;
   end Use_Directory;

begin
   Use_Directory;

   --  The images of a program's own modules, as <Module>/<digest>.skix,
   --  so that a later run doesn't compile them again (#1571). Without
   --  package state, //cache isn't there, and Leander compiles each time.
   Standard.Leander.Images.Set_Cache_Directory ("//cache");

   if Expression /= "" and then Main /= "" then
      Fail ("give an expression or a main, not both");
   end if;

   --  Leander has reported what went wrong when one of these fails: a
   --  compile error as it compiled, and a run-time error on standard
   --  error.

   if Expression /= "" then
      if not Standard.Leander.Run.Evaluate (Expression, Core) then
         Fail ("the expression failed");
      end if;
   elsif Main /= "" then
      if not Standard.Leander.Run.Run_Main (Main, Core, Report) then
         Fail (Main & " failed");
      end if;
   else
      declare
         Interpreter : Leander_Interpreter;
      begin
         Interpreter.Session.Open (Core, Timing => Report);
         Rose.Line_Editors.Run (Console, Interpreter);
         Interpreter.Session.Close;
      end;
   end if;
end Language.Leander.Leander;
