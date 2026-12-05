package Rose.Named_Files is

   --  The files and directories that Ada.Directories reaches by name (ADR
   --  0056). Ada.Directories does the arithmetic on names and keeps its
   --  searches; a provider resolves the names and makes the changes.
   --  The run-time system has no provider of its own: the userland
   --  library's Rose.Paths sets one when it sets the provider of
   --  Rose.File_Streams, when a command is given a current directory or
   --  the names role, or the program names a directory itself. Without a
   --  provider, Exists is False and the operations that need a directory
   --  raise Use_Error.
   --
   --  A provider raises Ada.IO_Exceptions.Name_Error for a name that is
   --  refused or names nothing, and Use_Error for a missing right, or a
   --  call that its server failed, as Ada.Directories says.

   type Entry_Kind is (Directory, Ordinary_File, Special_File);
   --  As Files.Directory.File_Kind, and Ada.Directories.File_Kind.

   type Byte_Count is range 0 .. Long_Long_Integer'Last;

   type Time_Stamp is mod 2 ** 64;
   --  Nanoseconds since 1970 UTC (ADR 0053), or 0 if the time isn't
   --  known.

   type Entry_Receiver is limited interface;
   --  What a listing gives each entry of a directory to.

   function Want
     (Receiver : in out Entry_Receiver;
      Name     : String;
      Kind     : Entry_Kind)
      return Boolean
      is abstract;
   --  Whether the entry Name, of Kind, is wanted. Size and time are read
   --  only for the entries that are (ADR 0056, section 4).

   procedure Add
     (Receiver : in out Entry_Receiver;
      Name     : String;
      Kind     : Entry_Kind;
      Size     : Byte_Count;
      Modified : Time_Stamp)
   is abstract;
   --  A wanted entry. Size is 0 for anything but an ordinary file.

   type Named_File_Provider is limited interface;

   function Full_Name
     (Provider : in out Named_File_Provider;
      Name     : String)
      return String
      is abstract;
   --  The full name of Name, from the default directory, without looking
   --  it up (ADR 0056, sections 1 and 2).

   function Current_Directory
     (Provider : in out Named_File_Provider)
      return String
      is abstract;
   --  The default directory's full name.

   procedure Set_Directory
     (Provider : in out Named_File_Provider;
      Name     : String)
   is abstract;
   --  Make the directory Name the default directory.

   function Exists
     (Provider : in out Named_File_Provider;
      Name     : String)
      return Boolean
      is abstract;
   --  Name names something. Raises Name_Error only if Name is refused.

   function Kind
     (Provider : in out Named_File_Provider;
      Name     : String)
      return Entry_Kind
      is abstract;

   function Size
     (Provider : in out Named_File_Provider;
      Name     : String)
      return Byte_Count
      is abstract;
   --  The size of an ordinary file; Use_Error for anything else.

   function Modified
     (Provider : in out Named_File_Provider;
      Name     : String)
      return Time_Stamp
      is abstract;

   procedure List
     (Provider  : in out Named_File_Provider;
      Directory : String;
      Receiver  : in out Entry_Receiver'Class)
   is abstract;
   --  Give each entry of Directory to Receiver, reading the directory
   --  once.

   procedure Create_Directory
     (Provider : in out Named_File_Provider;
      Name     : String)
   is abstract;

   procedure Delete_File
     (Provider : in out Named_File_Provider;
      Name     : String)
   is abstract;
   --  Delete an ordinary or a special file.

   procedure Delete_Directory
     (Provider : in out Named_File_Provider;
      Name     : String)
   is abstract;
   --  Delete an empty directory.

   procedure Rename
     (Provider : in out Named_File_Provider;
      Old_Name : String;
      New_Name : String)
   is abstract;
   --  Rename an entry within its directory; Use_Error if the names are in
   --  different directories (ADR 0056, section 5).

   procedure Copy_File
     (Provider    : in out Named_File_Provider;
      Source_Name : String;
      Target_Name : String)
   is abstract;
   --  Copy an ordinary file, committing the target once, when the copy
   --  is complete (ADR 0056, section 3).

   --  Arithmetic on names, which looks at the text only (ADR 0044; ADR
   --  0056, section 7). Ada.Directories and its child
   --  Hierarchical_File_Names share it.

   function Is_Valid_Name (Name : String) return Boolean;
   --  Name is not empty, has no ":" before its first "/", which would be
   --  a scheme, and no empty segment, except that a full name starts with
   --  "//" and any name may end with one "/". A name that starts with a
   --  single "/" is refused.

   function Is_Full (Name : String) return Boolean;
   --  Name is valid and starts with "//".

   function Without_Slash (Name : String) return String;
   --  Name without the "/" it may end with.

   function Root_Last (Name : String) return Natural;
   --  The index of the last character of "//root", if Name is full, and
   --  otherwise Name'First - 1.

   function Is_Root (Name : String) return Boolean;
   --  Name is valid and is "//root" alone, with or without a "/".

   function Last_Separator (Name : String) return Natural;
   --  The index of the last "/" of Without_Slash (Name) that separates
   --  two segments, or 0 if there is none: a simple name, or a root.

   procedure Set_Provider
     (Provider : not null access Named_File_Provider'Class);
   --  Resolve names with Provider from now on.

   function Has_Provider return Boolean;

   function Provider return not null access Named_File_Provider'Class
     with Pre => Has_Provider;

end Rose.Named_Files;
