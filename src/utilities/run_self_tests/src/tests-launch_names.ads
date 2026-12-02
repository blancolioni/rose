package Tests.Launch_Names is

   function Launch_Names_Test return Boolean;
   --  Launch commands by hand, with Rose.Command_Line.Launch_Client, to
   --  check that a command binds its launch call by name (ADR 0052,
   --  #1324): replaceable_test, with its names out of order and in
   --  another case, and with a cap and a word that it doesn't declare,
   --  which it ignores; replaceable_test with a name sent twice, which
   --  fails; and swap_probe without its Number, which has no default, and
   --  fails with "missing argument Number".

end Tests.Launch_Names;
