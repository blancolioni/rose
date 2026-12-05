package Rose.Paths.Directories is

   --  The files and directories that Ada.Directories reaches by name (ADR
   --  0056): the provider of Rose.Named_Files, over Rose.Paths.
   --
   --    Exists, Kind, Size,     any view: the entry in the directory that
   --    Modification_Time       holds it; a //name alone is a directory
   --    a search                any view: the directory's entries, read
   --                            once; size and time only for the entries
   --                            that are wanted
   --    Create_Directory,       a Writable_Directory, the one that holds
   --    Delete_File,            the entry
   --    Delete_Directory,
   --    Rename
   --    Copy_File               a Fixed_Directory to replace a file, a
   --                            Writable_Directory to create one; one
   --                            commit, when the copy is complete
   --
   --  The view is the type of the directory's object, tested by
   --  membership; a missing right, or a call that the directory's server
   --  fails, is Use_Error. Rename works within one directory, compared by
   --  full name, and raises Use_Error between two (ADR 0056, section 5).

   procedure Install;
   --  Make this the provider of Rose.Named_Files. Rose.Paths calls it when
   --  it is first given a directory.

end Rose.Paths.Directories;
