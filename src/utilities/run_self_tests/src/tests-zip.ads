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

   function Retype_Test return Boolean;
   --  Changing a file's kind (ADR 0074, section 8). A directory's
   --  ordinary file that holds a zip archive, with a version open, is
   --  changed to the zip kind: it is the archive, with the same bytes and
   --  times, the old file's caps fail, and a new version can be made. A
   --  change that can't be made fails and changes nothing: a name that
   --  isn't an entry, a directory, and an unknown kind. Changed back to
   --  text, the tree's caps fail, and the bytes are the archive's.

   function View_Test return Boolean;
   --  Viewing a file as a zip archive (ADR 0074, section 9). A table of
   --  kinds gives the zip kind's viewer, and none for a kind without one.
   --  A directory's ordinary file that holds a zip archive, viewed through
   --  it from a bank of the test's own, is the archive, read-only: its
   --  root's entries, a directory, and the lines and readers of its files,
   --  as the zip kind's are, with the file's size, times and bytes.
   --  Rewritten with bytes that aren't an archive, the view's tree fails;
   --  written with the archive again, the tree is back, and what was given
   --  out from the old one fails. Destroying the bank ends the view: its
   --  caps fail, and the file is as it was, an ordinary file of the
   --  archive's bytes.

end Tests.Zip;
