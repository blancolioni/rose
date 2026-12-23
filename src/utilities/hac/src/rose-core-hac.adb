--  The hac command (#1332): compile an Ada main procedure with HAC, the
--  HAC Ada Compiler (blancolioni/hac, a fork of zertovitch/hac), and run
--  it in HAC's virtual machine.
--
--  This takes the place of HAC's own main, hac.adb, which reads its
--  options from Ada.Command_Line. On Rose the shell binds the options
--  from this command's signature, and Ada.Command_Line holds only
--  Arguments, the program's own command line (ADR 0037). HAC_Pkg's source
--  search, compilation feedback and failure report are used as they are.

with Ada.Directories;
with Ada.Exceptions;
with Ada.IO_Exceptions;

with HAC_Pkg;
with HAC_Sys.Builder;
with HAC_Sys.Co_Defs;
with HAC_Sys.PCode.Interpreter;
with HAT;

with Rose.Interfaces.Files.Fixed_Directory;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Paths;

procedure Rose.Core.HAC
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Source        : String;
   Arguments     : Rose.Command_Line.String_List;
   Directory     : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Compile_Only  : Boolean := False;
   Verbosity     : Natural := 0)
is
   pragma Unreferenced (Arguments);
   --  The run-time system reads the arguments itself, for
   --  Ada.Command_Line, from the generated main (ADR 0037).

   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Ada.Calendar
   --  (#1455): HAC times its compilation, and the program can read the
   --  time.

   pragma Unreferenced (Create_Signal, Timer_Service);
   --  The generated main has given the run-time system the timer, and the
   --  cap that makes the signal cap the timer signals, so the program's
   --  delays wait (#363): HAC's virtual machine delays with Ada's own.

   package Interpreter renames HAC_Sys.PCode.Interpreter;

   procedure Use_Directory;
   --  Make Directory the current directory of Rose.Paths, with the view
   --  its type gives, so that the program's names are resolved in it
   --  (ADR 0045 and 0056). With Verbosity, say which view it is.

   procedure Run (BD : in out HAC_Sys.Builder.Build_Data);
   --  Run the compiled program, and fail if it ends with an exception
   --  that it didn't handle.

   procedure Fail (Message : String) with No_Return;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   ---------
   -- Run --
   ---------

   procedure Run (BD : in out HAC_Sys.Builder.Build_Data) is

      procedure Show_Line
        (File_Name   : String;
         Block_Name  : String;
         Line_Number : Positive);

      procedure Show_Line
        (File_Name   : String;
         Block_Name  : String;
         Line_Number : Positive)
      is
      begin
         HAC_Pkg.PLCE
           (File_Name & ": " & Block_Name & " at line"
            & Line_Number'Image);
      end Show_Line;

      procedure Trace_Back is new Interpreter.Show_Trace_Back (Show_Line);

      Post_Mortem : Interpreter.Post_Mortem_Data;

   begin
      Interpreter.Interpret_on_Current_IO
        (BD_CIO           => BD,
         Argument_Shift   => 0,
         Full_Script_Name => Ada.Directories.Full_Name (Source),
         Post_Mortem      => Post_Mortem);

      if Interpreter.Is_Exception_Raised (Post_Mortem.Unhandled) then
         HAC_Pkg.PLCE
           ("HAC VM: raised " & Interpreter.Image (Post_Mortem.Unhandled));
         HAC_Pkg.PLCE (Interpreter.Message (Post_Mortem.Unhandled));
         HAC_Pkg.PLCE ("Trace-back: approximate location");
         Trace_Back (Post_Mortem.Unhandled);
         Fail (Source & " raised "
               & Interpreter.Image (Post_Mortem.Unhandled));
      end if;

   exception
      when E : Interpreter.Abnormal_Termination =>
         Fail (Source & " stopped: "
               & Ada.Exceptions.Exception_Message (E));
   end Run;

   -------------------
   -- Use_Directory --
   -------------------

   procedure Use_Directory is
      use Rose.Interfaces.Files.Fixed_Directory;
      use Rose.Interfaces.Files.Writable_Directory;

      procedure Say (View : String);

      ---------
      -- Say --
      ---------

      procedure Say (View : String) is
      begin
         if Verbosity > 0 then
            HAC_Pkg.PLCE ("HAC: the program's directory is " & View);
         end if;
      end Say;

   begin
      if Directory in Writable_Directory_Object'Class then
         Rose.Paths.Use_Role
           ("Files.Current_Writable_Directory",
            Writable_Directory_Object'Class (Directory)
              .Writable_Directory_Cap);
         Say ("writable");
      elsif Directory in Fixed_Directory_Object'Class then
         Rose.Paths.Use_Role
           ("Files.Current_Fixed_Directory",
            Fixed_Directory_Object'Class (Directory).Fixed_Directory_Cap);
         Say ("fixed");
      else
         Rose.Paths.Use_Role
           ("Files.Current_Directory", Directory.Directory_Cap);
         Say ("read-only");
      end if;
   end Use_Directory;

   Source_Stream  : HAC_Sys.Co_Defs.Source_Stream_Access;
   BD             : HAC_Sys.Builder.Build_Data;
   Shebang_Offset : Natural := 0;
   Catalogue      : aliased HAC_Pkg.Path_Management.File_Catalogue;

   Trace : constant HAC_Sys.Co_Defs.Compilation_Trace_Parameters :=
     (pipe         => null,
      progress     => HAC_Pkg.Compilation_Feedback'Access,
      detail_level => Verbosity);

begin
   Use_Directory;

   HAC_Pkg.verbosity := Verbosity;
   HAC_Pkg.main_Ada_file_name := HAT.To_VString (Source);

   begin
      Catalogue.Source_Open (Source, Source_Stream);
   exception
      when Ada.IO_Exceptions.Name_Error =>
         Fail ("no source file named '" & Source & "'");
   end;
   Catalogue.Skip_Shebang (Source, Shebang_Offset);

   BD.Set_Main_Source_Stream (Source_Stream, Source, Shebang_Offset);
   BD.Set_Message_Feedbacks (Trace);
   BD.Set_File_Catalogue (Catalogue'Unchecked_Access);
   BD.Build_Main;
   Catalogue.Close (Source);

   if not BD.Build_Successful then
      Fail ("errors in " & Source & ": it was not built");
   elsif Compile_Only then
      return;
   elsif not BD.CD.Is_Executable then
      Fail (Source & " is not a procedure without parameters");
   end if;

   Run (BD);
end Rose.Core.HAC;
