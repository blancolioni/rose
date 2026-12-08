--  Rose's Raven_Tests_Config (#1510), in place of the one Alire generates
--  for raven/raven_tests: the harness names its crate with it, to find
--  its share directory through Resources.

package Raven_Tests_Config is
   pragma Pure;

   Crate_Version : constant String := "0.1.0";
   Crate_Name : constant String := "raven_tests";

end Raven_Tests_Config;
