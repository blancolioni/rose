--  Where Leander finds its modules in leander_precompile (#1560), which
--  compiles them on the build machine. The program says where, before it
--  compiles anything: Leander's own instance of the resources crate, which
--  looks beside the executable, isn't built here.

package Leander.Resources is

   procedure Set_Resource_Path (Path : String)
     with Pre => Path'Length > 0 and then Path (Path'Last) = '/';
   --  Make Path, ending in "/", the directory of Leander's resources.

   function Resource_Path return String;
   --  The directory of Leander's resources, ending in "/".

end Leander.Resources;
