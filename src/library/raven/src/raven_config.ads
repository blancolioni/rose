--  Rose's Raven_Config (#1510), in place of the one Alire generates for
--  blancolioni/raven. Raven.Features reads the version, OS and
--  architecture from it, for (features) and cond-expand.

package Raven_Config is
   pragma Pure;

   Crate_Version : constant String := "0.1.0";
   Crate_Name : constant String := "raven";

   Alire_Host_OS : constant String := "rose";

   Alire_Host_Arch : constant String := "i686";

   Alire_Host_Distro : constant String := "rose";

   type Build_Profile_Kind is (release, validation, development);
   Build_Profile : constant Build_Profile_Kind := release;

end Raven_Config;
