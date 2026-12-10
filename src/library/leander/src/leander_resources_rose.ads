--  Where Leander finds its standard library on Rose (#1483): through
--  //state, the package state over the package's library (ADR 0060), so
--  its Prelude is //state/modules/Prelude.hs. That is the user's own
--  Prelude, in the package state, if there is one, and otherwise the
--  library's, installed in library/language-leander/modules. A program
--  that uses Leander needs the Files.Package_State or
--  Files.Package_Library role for //state. On other systems this unit is
--  an instance of the resources crate, which finds Leander's share
--  directory from the executable's own path or an environment variable,
--  neither of which Rose has.

package Leander.Resources is

   function Resource_Path return String
   is ("//state/");
   --  The directory of Leander's resources, ending in "/".

end Leander.Resources;
