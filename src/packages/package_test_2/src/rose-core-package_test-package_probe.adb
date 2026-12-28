with Ada.Text_IO;

procedure Rose.Core.Package_Test.Package_Probe
  (Package_State          : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Package_Library        : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Previous_Package_State : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is

   --  The run-time system reaches the package roles itself, as //state
   --  (ADR 0060). Previous_Package_State has no name of its own there,
   --  so the command looks in it through its Directory interface.

   pragma Unreferenced (Package_State, Package_Library);

   Hello : constant String := "//state/hello.txt";
   --  The package's library file (scripts/make-test-packages).

   Probe : constant String := "//state/probe.txt";
   --  What the command writes in its package state.

   function First_Line (Path : String) return String;
   --  The first line of Path

   ----------------
   -- First_Line --
   ----------------

   function First_Line (Path : String) return String is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
      declare
         Line : constant String := Ada.Text_IO.Get_Line (File);
      begin
         Ada.Text_IO.Close (File);
         return Line;
      end;
   end First_Line;

begin
   Ada.Text_IO.Put_Line ("package-probe 2: library: " & First_Line (Hello));

   declare
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Probe);
      Ada.Text_IO.Put_Line (File, "probed by 2");
      Ada.Text_IO.Close (File);
   end;

   Ada.Text_IO.Put_Line ("package-probe 2: state: " & First_Line (Probe));
   Ada.Text_IO.Put_Line
     ("package-probe 2: previous: "
      & (if Previous_Package_State.Find_Entry ("probe.txt") /= 0
         then "has probe.txt" else "empty"));
end Rose.Core.Package_Test.Package_Probe;
