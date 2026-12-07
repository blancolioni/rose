--  Where Leander finds its standard library on Rose (#1483): in
--  //library/leander (ADR 0050), so its Prelude is
--  //library/leander/modules/Prelude.hs. On other systems this unit is an
--  instance of the resources crate, which finds Leander's share
--  directory from the executable's own path or an environment variable,
--  neither of which Rose has.

package Leander.Resources is

   function Resource_Path return String
   is ("//library/leander/");
   --  The directory of Leander's resources, ending in "/".

end Leander.Resources;
