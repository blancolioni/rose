with Ada.Command_Line;
with Ada.Directories;

package body Resources is

   -----------------
   -- Prefix_Path --
   -----------------

   function Prefix_Path return String is
      Executable : constant String :=
        Ada.Directories.Full_Name (Ada.Command_Line.Command_Name);
   begin
      return Ada.Directories.Containing_Directory (Executable)
        & "/" & Module_To_Prefix;
   end Prefix_Path;

   -------------------
   -- Resource_Path --
   -------------------

   function Resource_Path return String
   is (Prefix_Path & "/" & Resource_Dir_From_Prefix);

end Resources;
