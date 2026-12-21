package Tests.Zip is

   function Zip_Test return Boolean;
   --  Zip archives (ADR 0074). A directory given a table with the zip
   --  kind creates a file of it, which the zip command serves. Empty, its
   --  bytes aren't an archive, so its tree operations fail. Once a zip
   --  archive is written to it, the file is the archive's root: its
   --  entries, their kinds, sizes and times, directories with and without
   --  entries of their own, the lines of its files, readers that seek
   --  across the restart interval and past the end, a file that can't be
   --  read, and a version that is bytes only. Rewritten with bytes that
   --  aren't an archive, its tree fails and its bytes still work; written
   --  with the archive again, its tree is back, and what was given out
   --  from the old tree fails. Everything is in a bank of the test's own,
   --  which it destroys at the end.

end Tests.Zip;
