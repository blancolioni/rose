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
--  Inside this procedure, Leander is its own name, so Leander's packages
--  are named from Standard.

with Leander.Images;
with Leander.Repl;
with Leander.Run;

with Rose.Command_Line;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Paths;

procedure Language.Leander.Leander
  (Package_State   : in out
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

   procedure Use_Directory;
   --  Make Directory the current directory of Rose.Paths, with the view
   --  its type gives, so that the program's names, and Main, are resolved
   --  in it (ADR 0045 and 0056).

   procedure Fail (Message : String) with No_Return;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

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
      Standard.Leander.Repl.Start (Core, Timing => Report);
   end if;
end Language.Leander.Leander;
