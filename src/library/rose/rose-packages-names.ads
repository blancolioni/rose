--  The names of a package's major outside its archive (ADR 0077, section
--  9; #2078): its directory in the library, library/<name>, and its
--  state, home/package-state/<name>, which the packages server and petal
--  both name this way. The packages server's names for an archive and
--  for exec's programs start with the same name.
--
--  A command of the base system has no major: its package's directories
--  are named for the package alone, with "-" for ".", as they always
--  were (ADR 0040, ADR 0060).

package Rose.Packages.Names is

   pragma Pure;

   function Lower_Dashed (Name : String) return String;
   --  Name in lower case, with a dash for each dot and underscore, as
   --  scripts/package-format.py names an archive:
   --  "Rose.Core.Package_Test" is "rose-core-package-test".

   function Directory_Name
     (Package_Name : String;
      Major        : String)
      return String;
   --  "<package>-<major>", with the package Lower_Dashed: the name of the
   --  major's directory in the library and in home/package-state, such
   --  as "language-leander-1" for Language.Leander's major 1.

end Rose.Packages.Names;
