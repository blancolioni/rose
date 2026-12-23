package Tests.Contract is

   --  The shared test of Directory, File and Text.Lines (ADR 0074,
   --  implementation step 5; #1932). A tree served as a directory must be
   --  a directory in full, whoever serves it, so the same checks run,
   --  unchanged, against the same tree in three places: a directory that
   --  the test fills, a file of the zip kind, and a view of an ordinary
   --  file as Archives.Zip_Archive. The tree is the one in
   --  //library/rose-core-tests/contract.zip (scripts/make-contract-zip).

   function Contract_Test return Boolean;
   --  Check each tree: its entries, in order, their kinds and sizes, and
   --  finding them by name; each directory in it; each file's size,
   --  times and bytes, read to the end and past it; the lines of the two
   --  text files; that a name in another case finds nothing (ADR 0042,
   --  section 1); seeks forwards and backwards, across the zip restart
   --  interval, through a large deflated file of bytes that hardly
   --  compress and through a large one that compresses well; and that
   --  asking for the wrong kind of entry, or an entry or a line that
   --  isn't there, fails.
   --
   --  Then the cost of a view: the viewer reads the archive through
   --  count_file, which counts the bytes it reads, and once the large
   --  file has been read to its end, no seek in it may read more of the
   --  archive than the restart interval, the bytes asked for and two of
   --  the viewer's blocks (ADR 0074, section 5), however far it goes.

end Tests.Contract;
