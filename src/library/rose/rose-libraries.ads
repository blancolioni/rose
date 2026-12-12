with Rose.Capabilities;

package Rose.Libraries is

   --  The library's directory of a package, for a launcher that binds a
   --  command's library role (ADR 0062, section 4; #1523). Petal finds
   --  it its own way, from its named directories; a launcher that holds
   --  only the system directory finds it here, as //library is an entry
   --  of system (ADR 0050, section 4).

   function Package_Directory (Package_Name : String) return String;
   --  The name of Package_Name's directory in the library: in lower
   --  case, with "-" for ".", as Language.Raven gives language-raven.

   function Library_Directory
     (System       : Rose.Capabilities.Capability;
      Package_Name : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of Package_Name's directory
   --  in the library, which is the entry library of System, a
   --  Fixed_Directory. The library is read-only all the way down (ADR
   --  0050, section 3), so the Directory view gives nothing away. If
   --  there is no library, or no directory for the package in it, it is
   --  system's null directory instead (ADR 0060, section 1), and the
   --  null cap only if System is null or gives neither. The cap is the
   --  caller's, to delete once it has been given.

end Rose.Libraries;
