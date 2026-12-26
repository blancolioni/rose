package Tests.Library_Roles is

   function Library_Role_Test return Boolean;
   --  The library role Language.Leander_Library (ADR 0062, ADR 0065),
   --  which every launcher binds: its directory is
   --  //library/language-leander, and the Prelude can be read through it.

end Tests.Library_Roles;
