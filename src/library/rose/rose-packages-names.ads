--  The names of a package outside its archive (ADR 0077, section 9;
--  #2078, #2397). A package's name is a path of directories, the same
--  below the library and below home/package-state: each part of the name
--  is a directory, in lower case with "-" for "_", and each major of a
--  package installed as a package is a directory below the package's:
--  Language.Leander major 1 is language/leander/1. A command of the base
--  system has no major, and its package's files are in the package's
--  own directory, rose/core for Rose.Core.
--
--  An archive and exec's name for a program are names, not paths: they
--  keep a dash for each dot, language-leander-1.

package Rose.Packages.Names is

   pragma Pure;

   function Lower_Dashed (Name : String) return String;
   --  Name in lower case, with a dash for each dot and underscore, as
   --  scripts/package-format.py names an archive:
   --  "Rose.Core.Package_Test" is "rose-core-package-test".

   function Dashed_Name
     (Package_Name : String;
      Major        : String)
      return String;
   --  "<package>-<major>", with the package Lower_Dashed: the start of the
   --  name of a major's archive, and of exec's names for its programs,
   --  such as "language-leander-1".

   function Package_Path (Package_Name : String) return String;
   --  The package's directory as a path: each part of its name in lower
   --  case, with "-" for "_", and "/" between them: "Rose.Core.Package_Test"
   --  is "rose/core/package-test".

   function Major_Path
     (Package_Name : String;
      Major        : String)
      return String;
   --  "<path>/<major>", with the package's Package_Path: the major's
   --  directory below the library and below home/package-state, such as
   --  "language/leander/1" for Language.Leander's major 1.

end Rose.Packages.Names;
