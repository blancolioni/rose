with Ada.Strings.Unbounded;

package body Leander.Resources is

   Path_Value : Ada.Strings.Unbounded.Unbounded_String :=
                  Ada.Strings.Unbounded.To_Unbounded_String ("//state/");

   -------------------
   -- Resource_Path --
   -------------------

   function Resource_Path return String is
   begin
      return Ada.Strings.Unbounded.To_String (Path_Value);
   end Resource_Path;

   -----------------------
   -- Set_Resource_Path --
   -----------------------

   procedure Set_Resource_Path (Path : String) is
   begin
      Path_Value := Ada.Strings.Unbounded.To_Unbounded_String (Path);
   end Set_Resource_Path;

end Leander.Resources;
