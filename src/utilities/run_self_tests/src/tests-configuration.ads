package Tests.Configuration is

   function Configuration_Test return Boolean;
   --  Read settings through Rose.Configuration (#732), from two layers,
   --  each a new directory: overrides, then defaults. An override hides
   --  only its own leaf, a branch doesn't hide a leaf, children come from
   --  both layers once each, a missing leaf gives the default, a bad one
   --  raises Format_Error, and a large leaf is read through a reader.

end Tests.Configuration;
