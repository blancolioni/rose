package Rose.Paths.Text_Files is

   --  The files that Ada.Text_IO opens by name (ADR 0045, section 5): the
   --  provider of Rose.File_Streams, over Rose.Paths.
   --
   --    Open, In_File        any view: the file's reader, or a special
   --                         file's reader
   --    Open, Out_File       a Fixed_Directory or wider: a new version of
   --                         the file, rewritten
   --    Open, Append_File    a Fixed_Directory or wider: a new version,
   --                         written after what it has
   --    Create, existing     as Out_File
   --    Create, new name     a Writable_Directory: Create_File makes the
   --                         entry at once (ADR 0027), then as Out_File
   --    Close                commits the version, then releases it
   --
   --  The view is the type of the directory's object, tested by
   --  membership; a missing right is Use_Error. A file that is still open
   --  when the program ends is released without a commit. Delete raises
   --  Use_Error, and Form strings are ignored.

   procedure Install;
   --  Make this the provider of Rose.File_Streams. Rose.Paths calls it
   --  when it is first given a directory.

end Rose.Paths.Text_Files;
