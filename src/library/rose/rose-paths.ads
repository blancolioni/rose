with Ada.IO_Exceptions;

with Rose.Capabilities;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Fixed_Directory;
with Rose.Interfaces.Files.Writable_Directory;

private with Ada.Strings.Unbounded;

private with Rose.Interfaces.Files.Directory.Client;
private with Rose.Interfaces.Files.Fixed_Directory.Client;
private with Rose.Interfaces.Files.Writable_Directory.Client;

package Rose.Paths is

   --  Names of files and directories, as a program reads them (ADR 0045,
   --  section 1), with the rules that petal follows (ADR 0044):
   --
   --    //./path      starts from the current directory that the command
   --                  was granted, one of the Files.Current_*_Directory
   --                  roles (ADR 0056, section 1);
   --    //name/path   starts from the directory called name: the
   --                  program's own table of names first (Add_Name), then
   --                  //library/<package>, //state and //cache, and then
   --                  the Files.Named_Directories role, if the program
   --                  has it;
   --    //library/<package>/path
   --                  starts from a library role's directory (ADR 0062,
   --                  section 4), the package's directory in the library,
   --                  read-only. Any other //library/... path goes to the
   --                  names role. Without that role, //library alone
   --                  lists the library roles' packages, and can't be
   --                  used in any other way;
   --    //state/path  is the package's state over its library (ADR 0060,
   --                  section 3), if the program has the
   --                  Files.Package_State or Files.Package_Library role:
   --                  each segment is looked up in the package state
   --                  first, and then in the library;
   --    //cache/path  starts from the directory cache in the package
   --                  state (ADR 0060, section 4), which is made the
   --                  first time it is named;
   --    path          starts from the default directory, which is //.
   --                  until Set_Default_Directory moves it (ADR 0056,
   --                  section 2).
   --
   --  Segments are separated by "/". A "." is skipped, and a ".." goes
   --  back to the directory before it. A "/" at the end is allowed. A
   --  relative path is resolved as if it followed the default directory's
   --  full name, so its ".." can go back past the default directory.
   --  Refused, with Name_Error:
   --
   --    * /path: the program has its current directory, not the root it
   --      is in;
   --    * a ".." that would climb above //. or above a //name;
   --    * an empty segment, an empty name after "//", and a ":" before
   --      the first "/", which would be a scheme;
   --    * a name that is in neither the table nor the names role, and a
   --      relative path when there is no current directory.
   --
   --  A walk keeps the view of the directory it starts from (ADR 0036): a
   --  Writable_Directory gives writable directories below it, a
   --  Fixed_Directory fixed ones, and a Directory read-only ones. The
   --  view is found from the type of the directory's object, with a
   --  membership test, and never by asking its server.
   --
   --  Ada.Text_IO opens files through this package (Rose.Paths.Text_Files),
   --  and Ada.Directories resolves its names the same way
   --  (Rose.Paths.Directories).

   Name_Error : exception renames Ada.IO_Exceptions.Name_Error;
   Use_Error  : exception renames Ada.IO_Exceptions.Use_Error;

   type View is (Read_Only, Fixed, Writable);
   --  What a directory lets a program do (ADR 0036): look (a Directory),
   --  also write the files in it (a Fixed_Directory), or also add,
   --  rename and delete entries (a Writable_Directory).

   procedure Use_Role
     (Name : String;
      Cap  : Rose.Capabilities.Capability);
   --  Keep Cap if Name is a role this package uses:
   --  Files.Current_Directory, Files.Current_Fixed_Directory or
   --  Files.Current_Writable_Directory, the current directory, with the
   --  view the role names (ADR 0045, section 2),
   --  Files.Named_Directories (section 3), or Files.Package_State and
   --  Files.Package_Library, the two layers of //state (ADR 0060). Other
   --  names, and a null Cap, are ignored. The cap stays the caller's: it
   --  is never deleted here. Rose.Command_Line.Launch.Use_Role calls
   --  this for each role member of a command.

   procedure Use_Library
     (Package_Name : String;
      Cap          : Rose.Capabilities.Capability);
   --  Keep Cap, the directory of a library role (ADR 0062), as
   --  //library/<package>: Package_Name in lower case, with "/" for ".",
   --  as Language.Raven gives //library/language/raven (ADR 0077, section
   --  9). It is read-only.
   --  Given again for the same package, the new cap replaces the old. A
   --  null Cap is ignored. The cap stays the caller's: it is never
   --  deleted here. Rose.Command_Line.Launch.Use_Library calls this for
   --  each library role of a command.

   function Has_Current_Directory return Boolean;

   function Current_View return View
     with Pre => Has_Current_Directory;

   --  The table of names (ADR 0045, section 4). It holds as many names
   --  as the program adds, of any length. The name "." is the current
   --  directory that the command was granted (ADR 0056, section 1), which
   --  the program can't add or remove.

   procedure Add_Name
     (Name      : String;
      Directory : in out Rose.Interfaces.Files.Directory
                    .Directory_Object'Class);
   --  Name Directory in the table, so that //Name starts from it, with
   --  the view its type has. A name already in the table is given the new
   --  directory. Directory's caps stay the caller's, who must keep them
   --  while the name is in the table. Raises Name_Error if Name is empty,
   --  "." or "..", or has a "/" or a ":", and Use_Error if Directory has
   --  no cap.

   procedure Remove_Name (Name : String);
   --  Take Name out of the table, if it is there. A Location that Find
   --  left in the named directory must be released first.

   --  Full names and the default directory (ADR 0056, sections 1 and 2).

   function Full_Name (Path : String) return String;
   --  Path as a full name: //. or //name, then its segments, with no
   --  ".", "..", or "/" at the end. A relative path starts from the
   --  default directory. The name is not looked up. Raises Name_Error if
   --  Path is refused.

   function Default_Directory return String;
   --  The default directory's full name. It starts as //.

   procedure Set_Default_Directory (Path : String);
   --  Make the directory Path the default directory, from which relative
   --  paths start. Raises Name_Error if Path is refused or doesn't name a
   --  directory. The rights follow the name: a default directory under
   --  //. has the view that the command was granted.

   --  Where a path leads.

   type Location is limited private;
   --  A directory, with its view, and the last segment of the path, the
   --  name of an entry in it, unless the path names the directory itself
   --  (as "//home", "." and "a/.." do). The directories that a walk opens
   --  are the location's own, and Release closes them.

   procedure Find
     (Path  : String;
      Where : in out Location);
   --  Walk Path to the directory that holds its last segment. Raises
   --  Name_Error, with a message that says why, if the path is refused,
   --  or a directory on the way isn't there. Where is released first.

   procedure Find_Directory
     (Path  : String;
      Where : in out Location);
   --  Walk Path to the directory it names, which Where then holds, with
   --  no entry name. Raises Name_Error if the path is refused, or doesn't
   --  name a directory.

   procedure Release (Where : in out Location);
   --  Close the directories that Find opened. Where can be used again.

   procedure Prepare_Write (Where : in out Location)
     with Pre => Has_Entry_Name (Where);
   --  Make Where ready for its entry to be created or replaced. Under
   --  //state, the directories on the path that are only in the library
   --  are made in the package state, and Where moves to the package
   --  state's directory, so that the entry is written there and hides
   --  the library's (ADR 0060, section 3). It stays where it is if the
   --  entry it sees is a library directory or special file, which can't
   --  be replaced. Elsewhere it does nothing. Raises Use_Error if a
   --  directory can't be made.

   function Has_Entry_Name (Where : Location) return Boolean;
   --  The path ended with a name, which may or may not be an entry.

   function Entry_Name (Where : Location) return String
     with Pre => Has_Entry_Name (Where);

   function Directory_View (Where : Location) return View;

   function Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Directory
                .Directory_Object'Class;
   --  The directory that holds the entry, or that the path names. Raises
   --  Use_Error for //library alone without the names role, which has no
   --  directory of its own (ADR 0062, section 4).

   function Fixed_Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Fixed_Directory
                .Fixed_Directory_Object'Class
     with Pre => Directory_View (Where) in Fixed | Writable;

   function Writable_Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Writable_Directory
                .Writable_Directory_Object'Class
     with Pre => Directory_View (Where) = Writable;

private

   type Handle is limited
      record
         Kind           : View := Read_Only;
         Is_Open        : Boolean := False;
         Read_Client    : aliased Rose.Interfaces.Files.Directory.Client
           .Directory_Client;
         Fixed_Client   : aliased Rose.Interfaces.Files.Fixed_Directory
           .Client.Fixed_Directory_Client;
         Writable_Client : aliased Rose.Interfaces.Files.Writable_Directory
           .Client.Writable_Directory_Client;
      end record;
   --  A directory, through the client of its view.

   type Handle_Access is access all Handle;

   type Location is limited
      record
         Own       : aliased Handle;
         --  The directory that the walk opened, if Owned.
         Current   : Handle_Access;
         --  The directory: Own, the current directory, or a name's.
         Name      : Ada.Strings.Unbounded.Unbounded_String;
         Has_Name  : Boolean := False;

         --  A path under //state has two layers (ADR 0060, section 3).

         Overlay   : Boolean := False;
         Top       : Handle_Access;
         --  The deepest directory on the path that is in the package
         --  state, the package state itself, or Own; null if the program
         --  has no package state.
         Pending   : Ada.Strings.Unbounded.Unbounded_String;
         --  The directories on the path below Top that are only in the
         --  library, each followed by "/"; empty when Top is the path's
         --  directory.
         Lower_Own : aliased Handle;
         Lower     : Handle_Access;
         --  The path's directory in the library, the library itself, or
         --  Lower_Own; null if the library has none. Current is Top or
         --  Lower.

         Library_Root : Boolean := False;
         --  The path is //library alone, without the names role: the
         --  library roles' packages, with no directory of their own
         --  (ADR 0062, section 4). Current is null.
      end record;

   function Is_Library_Root (Where : Location) return Boolean
   is (Where.Library_Root);

   procedure Iterate_Libraries
     (Process : not null access procedure
        (Name      : String;
         Directory : not null access Rose.Interfaces.Files.Directory
                       .Directory_Object'Class));
   --  Call Process for each library role's directory, by its name in
   --  //library, in order of name.

   function Merged_Lower
     (Where : in out Location)
      return access Rose.Interfaces.Files.Directory.Directory_Object'Class;
   --  The library's directory whose entries a listing of Where's
   --  directory adds to Current's, each that Current hasn't, or null.

end Rose.Paths;
