package Tests.Times is

   function Times_Test return Boolean;
   --  Launch a directory server, with the clock, and check each row of
   --  ADR 0053's section 3 that a test can reach: creating a file, a
   --  directory and a special file sets their times and changes the
   --  directory; a write to the file changes it; a write into a version
   --  changes only the version, and its commit changes the file; a
   --  rollback and a release change nothing; and renaming and deleting
   --  change only the directory. The directory gives each entry's times
   --  as the entry does. Between steps, the test waits for the clock to
   --  move on a tick, so that a change and no change can be told apart.

end Tests.Times;
