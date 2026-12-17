with Ada.Strings.Unbounded;

package body Rose.UI.Library is

   Current : Ada.Strings.Unbounded.Unbounded_String :=
     Ada.Strings.Unbounded.To_Unbounded_String (Default_Directory);

   ------------------------
   -- Default_Stylesheet --
   ------------------------

   function Default_Stylesheet return String is
   begin
      return Directory & "/default.css";
   end Default_Stylesheet;

   ---------------
   -- Directory --
   ---------------

   function Directory return String is
   begin
      return Ada.Strings.Unbounded.To_String (Current);
   end Directory;

   -------------------
   -- Set_Directory --
   -------------------

   procedure Set_Directory (Path : String) is
   begin
      Current := Ada.Strings.Unbounded.To_Unbounded_String (Path);
   end Set_Directory;

end Rose.UI.Library;
