--  The part of the resources crate's generic that Raven's test harness
--  uses (#1510), for its host build in raven_tests.gpr. As in the crate,
--  a crate's prefix is Module_To_Prefix from the executable's directory,
--  and its resources are Resource_Dir_From_Prefix under that.
--
--  The crate also reads a <CRATE>_ALIRE_PREFIX variable and finds the
--  executable through C; this needs neither.

generic
   Crate_Name : String;
   Resource_Dir_From_Prefix : String := "share/" & Crate_Name & "/";
   Module_To_Prefix : String := "..";
package Resources is

   function Prefix_Path return String;

   function Resource_Path return String;

end Resources;
