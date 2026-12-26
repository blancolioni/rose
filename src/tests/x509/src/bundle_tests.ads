procedure Bundle_Tests (Path : String);
--  Every certificate in the root bundle Path, or in the system's own if
--  Path is empty, must decode (#1861): Fedora's or Debian's, whichever is
--  there. If neither is, say so and check nothing.
