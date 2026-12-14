--  Where Leander finds its standard library on Rose (#1483): through
--  //state, the package state over the package's library (ADR 0060), so
--  its Prelude is //state/modules/Prelude.hs. That is the user's own
--  Prelude, in the package state, if there is one, and otherwise the
--  library's, installed in library/language-leander/modules. A program
--  that uses Leander needs the Files.Package_State or
--  Files.Package_Library role for //state, or else says where the
--  library is with Set_Resource_Path: trellis, through its library
--  role Language.Leander_Library, at //library/language-leander/ (ADR
--  0065). On other systems this unit is an instance of the resources
--  crate, which finds Leander's share directory from the executable's
--  own path or an environment variable, neither of which Rose has.

package Leander.Resources is

   procedure Set_Resource_Path (Path : String)
     with Pre => Path'Length > 0 and then Path (Path'Last) = '/';
   --  Make Path, ending in "/", the directory of Leander's resources,
   --  before anything is compiled.

   function Resource_Path return String;
   --  The directory of Leander's resources, ending in "/": //state/
   --  unless Set_Resource_Path has said otherwise.

end Leander.Resources;
