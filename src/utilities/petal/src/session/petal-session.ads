with Ada.Exceptions;
with Interfaces;

with Rose.Capabilities;

with Rose.Interfaces.Users.User;

package Petal.Session is

   --  The user and the directories that petal is given (ADR 0003): the
   --  user's User interface, and a table of named directories whose
   --  first entry is the user's home directory, home (ADR 0002,
   --  section 5), and which also has system (ADR 0035, ADR 0044).

   --  The current directory (#342) is one of the named directories, its
   --  root, and a path from it. A directory doesn't know its parent, so
   --  petal keeps the directories on the path. It starts as home.

   --  Every path petal reads is a URI reference (ADR 0044): //name/path
   --  starts from the named directory name, /path from the root of the
   --  current directory, and any other path from the current directory.
   --  "." is the directory itself, and ".." the one before it on the
   --  path. ".." above a named directory, an empty name between two "/",
   --  a name that isn't in the table, and a ":" before the first "/" (a
   --  scheme) are errors, which Path_Error describes.

   --  A file whose kind is an archive, such as Archives.Zip_Archive, is a
   --  directory as well as a file (ADR 0074, section 1): a path goes into
   --  it, and it can be the current directory. Petal knows it by the kind
   --  that its directory records, never by its name. Everything in it is
   --  read-only, so it is granted only as a Directory, and nothing in it
   --  can be written: Path_Error says "'path' is read-only".

   --  A name on a path can be NAME;KIND, a segment with a parameter (RFC
   --  3986, section 3.3): a view of the ordinary file NAME as KIND, an
   --  archive kind such as Archives.Zip_Archive, whatever kind its
   --  directory records (ADR 0074, section 9). KIND is compared without
   --  regard to case. Petal launches the kind's viewer, which the viewing
   --  table gives, in a bank of its own below petal's, and destroys the
   --  bank to end the view. The view is a directory, read-only, as an
   --  archive is, and at the end of a path it is a file as well: the file
   --  of its kind that the viewer gave. A view on the current directory's
   --  path lasts until the current directory leaves it, and one that a
   --  command's path goes through lasts until Release_Files. A name
   --  can't contain ";", since petal reads it as a view's.

   --  Petal also has a table of schemes (ADR 0057, section 1), whose caps
   --  resolve a whole word, scheme included, to something to read. A word
   --  with a scheme in the table is accepted only where something is
   --  read, by Open_Reader, and is refused as a path everywhere else.

   procedure Start (User : in out Rose.Interfaces.Users.User
     .User_Object'Class);
   --  Start the session of User, with User's home directory as home. A
   --  user with no home directory has no current directory.

   procedure Run_File (Name : String; Found : out Boolean);
   --  Run each line of the file at the path Name as if it had been typed,
   --  but without echoing it or showing a prompt. A relative path is from
   --  the current directory. A line that fails doesn't stop the rest, and
   --  what a line changes, such as the current directory, stays changed
   --  for the next. A carriage return at the end of a line is dropped.
   --  Found is False, and nothing runs, if there is no ordinary file at
   --  Name.

   procedure Run_Startup_File (Name : String);
   --  Run_File, from the current directory, which is home when the
   --  session starts. Do nothing if there is no such file, which is not
   --  an error: a user need have no .petalrc, and no display start script
   --  (#1327).

   procedure Set_System (Directory : Rose.Capabilities.Capability);
   --  Name Directory, the cap of a Fixed_Directory interface, system in
   --  the table (ADR 0035, section 2; ADR 0036, section 3; ADR 0044,
   --  section 3), unless it is null. Nothing in it can be added, renamed
   --  or deleted, and a command gets it, or a directory in it, as a
   --  read-only Directory, or as a Fixed_Directory if the command asks
   --  for that view, but never writable. If it has a directory called
   --  library, name that library too, fixed in the same way (ADR 0050). A
   --  system installed before the library has none, and so no //library.

   procedure Set_Viewing (Table : Rose.Capabilities.Capability);
   --  Keep Table, the cap of kinds's Viewing_Kind_Table interface (ADR
   --  0074, section 9), which petal launches viewers from for NAME;KIND.
   --  Without it, as on a system updated from one that gave petal none,
   --  a view fails, and Path_Error says that petal has no viewers.

   procedure Add_Directory
     (Name      : String;
      Directory : Rose.Capabilities.Capability);
   --  Name Directory, the cap of a Writable_Directory interface, in the
   --  table, or report that the table is full. The table keeps the cap.

   procedure Add_Scheme
     (Name   : String;
      Scheme : Rose.Capabilities.Capability);
   --  Name Scheme, the cap of a Files.Scheme interface, in the table of
   --  schemes, unless it is null. Name is in lower case: schemes are
   --  compared without regard to case (RFC 3986, section 3.1). The table
   --  keeps the cap. If the table is full, the cap is deleted.

   function Home_Tree return Rose.Capabilities.Capability;
   --  The Common.Tree interface of the user's home, which its client
   --  keeps, or the null cap if there is no home. The caller doesn't
   --  delete it.

   procedure Set_Packages (Installed : Rose.Capabilities.Capability);
   --  Keep Installed, the packages server's Packages.Installed view of
   --  the system's layer (ADR 0077, section 2; #2078), which binds a
   --  package command's roles and library roles with a major. Without
   --  it, every command is bound as the base system's.

   procedure Set_Layer (Layer : Rose.Capabilities.Capability);
   --  Bind a package command's roles, and library roles with a major,
   --  from the Packages.Installed view of Layer, the user's own layer of
   --  packages, a Packages.Maintenance, in place of Set_Packages's: the
   --  layer answers from the user's packages, then the system's (ADR
   --  0077, section 3; #2083). Nothing if Layer is null, or has no such
   --  view. Called before anything is bound.

   function Packages_Installed return Rose.Capabilities.Capability;
   --  The cap that Set_Packages kept, for the commands with the
   --  Packages.Installed_Service role, or the null cap. The caller
   --  doesn't delete it.

   function Package_Major
     (Package_Name : String;
      Version      : String)
      return String;
   --  The major of Version, ADR 0077 section 9's, if the system's layer
   --  of packages has the package Package_Name in that major: then a
   --  command whose metadata gives that package and version is the
   --  package's, and its roles are bound to the major's directories
   --  (#2078). "" for a command of the base system, whose package isn't
   --  installed as a package, or if petal has no packages.

   function Package_State
     (Package_Name : String;
      Major        : String := "")
      return Rose.Capabilities.Capability;
   --  The Writable_Directory of home/package-state/<package> (ADR 0040),
   --  where <package> is Package_Name's path, as
   --  Rose.Packages.Names.Package_Path gives it, such as language/raven,
   --  or, for a package's Major, home/package-state/<package>/<major>
   --  (ADR 0077, section 9; #2078, #2397), each directory made if it
   --  isn't there, or the null cap if there is no home or it can't be
   --  made. Release_Files deletes the cap.

   function Package_Library
     (Package_Name : String;
      Major        : String := "")
      return Rose.Capabilities.Capability;
   --  The package's directory in the library, library/<package> (ADR
   --  0060, section 1), named as for Package_State, as a read-only
   --  Directory; or, if the library has no such directory, the system
   --  directory's null-directory (ADR 0040, section 5). With a Major
   --  that the system's layer of packages has, the major's directory,
   --  library/<package>-<major>, which the packages server gives (ADR
   --  0077, section 9; #2078); without it, as for no major. The null cap
   --  if petal has neither. Release_Files deletes the cap.

   function Previous_Package_State
     (Package_Name : String;
      Major        : String)
      return Rose.Capabilities.Capability;
   --  For the Previous_Package_State role (ADR 0077, section 9; #2084):
   --  the state directory of the newest major of Package_Name before
   --  Major that the user has, home/package-state/<package>-<major>,
   --  read-only, so that a new major's first run can convert it; or, if
   --  there is none, or Major is "" for a command of the base system, the
   --  system directory's null-directory. The null cap only if petal has
   --  neither. Release_Files deletes the cap.

   function Path_Error return String;
   --  Why the last path that couldn't be resolved couldn't be.

   type Directory_View is (Read_Only_View, Fixed_View, Writable_View);
   --  The view of a directory that a command asks for (ADR 0036), from
   --  the narrowest to the widest.

   procedure Find_Grant
     (Path  : String;
      View  : Directory_View;
      Grant : out Rose.Capabilities.Capability;
      Found : out Boolean);
   --  A grant of the directory at Path (ADR 0044, section 2), narrowed to
   --  View. Read_Only_View, for an in Directory argument, is the interface
   --  cap of its Directory interface, which has only the lookup
   --  operations (ADR 0003, section 1). Fixed_View is the cap of its
   --  Fixed_Directory interface, whose files can be written but whose
   --  names can't change (ADR 0036), which petal has of every directory
   --  it holds, writable or fixed (#1453). Writable_View, for an in
   --  Writable_Directory argument, is the cap of its Writable_Directory
   --  interface, so the command's changes take effect as it makes them
   --  (ADR 0012, section 3), and there is none in system. A grant of a
   --  named directory itself is petal's own, and kept. A grant of a
   --  directory below one is petal's until Release_Files deletes it.
   --  Found is False, with Path_Error saying why, if there is no grant.

   type File_Lookup is (File_Found, No_Such_File, Not_A_File, Bad_Path);
   --  Bad_Path: Path_Error says why the path couldn't be resolved.

   procedure Find_File
     (Path     : String;
      Writable : Boolean;
      File     : out Rose.Capabilities.Capability;
      Result   : out File_Lookup);
   --  For an in File argument (#344): the interface cap of the read-only
   --  File interface of the ordinary file at Path. If Writable, for an in
   --  Writable_File argument, it is the file's Writable_File interface,
   --  so the command's changes take effect as it makes them (ADR 0026).
   --  Result says whether there is such a file. The cap is petal's until
   --  Release_Files deletes it.

   procedure Open_Reader
     (Path   : String;
      Reader : out Rose.Capabilities.Capability;
      Result : out File_Lookup);
   --  For an in Reader argument whose default is standard input (#395):
   --  a reader of its own on the ordinary file at Path, from the start of
   --  the file (ADR 0009), or the reader of the special file at Path (ADR
   --  0035, section 5). If Path starts with a scheme in the table of
   --  schemes, it is a reader on what the scheme's cap resolves Path to,
   --  and Result is Bad_Path, with Path_Error saying why, if the scheme
   --  can't resolve it or open a reader on it (ADR 0057, section 2).
   --  Reader is the reader's Read cap, which the command reads as it
   --  reads standard input. Result is as for Find_File. The reader is
   --  petal's until Release_Files releases it.

   function Holds_Files return Boolean;
   --  Open_Reader or New_Version has given petal a reader or a version
   --  since Release_Files or Release_Versions, or a path has gone
   --  through a view that petal holds for the command. A background job
   --  can't have them, since they are released when the launch returns
   --  (#142).

   procedure Release_Files;
   --  Delete the caps that Find_File and Find_Grant have returned since
   --  the last call, release the readers that Open_Reader has opened,
   --  and end the views that their paths went through, once the command
   --  they were bound for has run.

   type Version_Lookup is
     (Version_Made, Not_A_Version_File, No_Version, Bad_Path,
      Record_File, Appending_Records);
   --  Bad_Path: Path_Error says why the path couldn't be resolved.
   --  Record_File: the file holds records, and the command writes text.
   --  Appending_Records: ">>" would add records to an ordinary file
   --  that isn't empty (#1755).

   procedure New_Version
     (Path   : String;
      File   : out Rose.Capabilities.Capability;
      Result : out Version_Lookup);
   --  For an in Transactional_Writable_File argument (ADR 0026): a
   --  version of the file at Path, from the file's own New_Version, which
   --  the command commits. If there is no such entry, the file is created
   --  first, so a command that fails leaves it empty (ADR 0027). The
   --  version starts as a copy of the file, and the command empties it if
   --  it replaces the file (ADR 0009, section 4). File is the interface
   --  cap of the version. Result says whether the version was made: not
   --  if Path is not a file, or the directory or the file refuses. The
   --  version is petal's until Release_Versions.

   procedure Release_Versions;
   --  Release the versions that New_Version has made since the last call,
   --  and the targets that Open_Target has opened, once the command they
   --  were bound for has ended, whether it completed or failed. What the
   --  command didn't commit is dropped.

   function Has_Scheme (Path : String) return Boolean;
   --  Whether Path starts with a scheme in the table of schemes (ADR
   --  0057, section 1).

   procedure Get_Removable
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean);
   --  For an in Common.Removable argument given a word with a scheme in
   --  the table (ADR 0057, section 8): what the scheme's Get_Removable
   --  resolves Path to. Removable is its Releasable_Removable cap, which
   --  is petal's, to release and delete (Petal.Removals) once the command
   --  has ended. Found is False, with Path_Error saying why, if Path has
   --  no scheme in the table or the scheme can't resolve it.

   procedure Open_Target
     (Path   : String;
      Target : out Rose.Capabilities.Capability;
      Result : out Version_Lookup);
   --  For an in Streams.Transactional_Rewritable argument given a word
   --  with a scheme in the table (ADR 0057, section 7): a target opened
   --  on what the scheme's Get_Writable resolves Path to, which the
   --  command rewrites and commits. Target is its interface cap, and
   --  Result is Version_Made. Result is Bad_Path, with Path_Error saying
   --  why, if the scheme can't resolve Path or open a target on it, and
   --  No_Version if Path has no scheme in the table. The target is
   --  petal's until Release_Versions, which releases it, and drops what
   --  wasn't committed.

   procedure Redirect_Output
     (Path    : String;
      Append  : Boolean;
      Records : Boolean;
      Output  : out Rose.Capabilities.Capability;
      Result  : out Version_Lookup);
   --  For "> Path" and ">> Path" (#338): a version of the file at Path,
   --  made as New_Version makes one, and a writer on it: Rewrite, which
   --  empties the version, or Append if Append (ADR 0009, section 4).
   --  Output is the writer's Write cap, for the command's standard
   --  output. The command doesn't know about the file, so the version is
   --  petal's to commit (ADR 0026), in End_Redirection. If Path is a
   --  special file, Output is its writer, and nothing is committed (ADR
   --  0035, section 5). Result is as for New_Version.
   --
   --  Records is True if the command writes records to its standard
   --  output (#1317). A file that is created for them is a record file,
   --  of Records.Sequence's kind (ADR 0047, section 1), or an ordinary
   --  one if the directory can't make files of a kind. A file's kind is
   --  fixed when its name is created: ">" replaces what the file holds,
   --  and records can go in an ordinary file, but text can't go in a
   --  record file (Result is Record_File). Records that ">>" adds to a
   --  record file go after its own, without their list's header, if they
   --  are of its record, which the records command checks as they are
   --  written (#1755). Records can't be added to an ordinary file that
   --  isn't empty (Appending_Records), where they would follow text, or
   --  make a second list.

   function Redirection_Writer return Rose.Capabilities.Capability;
   --  The Writer interface of the writer that Redirect_Output made, for a
   --  command that passes its output on to another process (#1632), or
   --  the null cap if there is none.

   procedure End_Redirection (Completed : Boolean);
   --  The command whose output Redirect_Output redirected has ended:
   --  release the writer, commit the version if the command Completed,
   --  and release the version, which drops what wasn't committed. A
   --  failed command leaves the file as it was. Do nothing if there is no
   --  redirection.

   procedure Current_Grant
     (View  : Directory_View;
      Grant : out Rose.Capabilities.Capability;
      Found : out Boolean);
   --  A grant of the current directory, narrowed to View as Find_Grant
   --  narrows one, for an in Directory argument that is not given, or a
   --  command's current-directory role (ADR 0045, section 2). Found is
   --  False, with Path_Error saying why, if there is no current
   --  directory, or View is Writable_View and the current directory is
   --  fixed, as in system, or View is wider than Read_Only_View and the
   --  current directory is in an archive, which is read-only.

   function Current_Directory_Is_Read_Only return Boolean;
   --  True if the current directory is an archive, or in one, and so is
   --  read-only (ADR 0074, section 3).

   function Current_Directory_Is_Fixed return Boolean;
   --  True if the current directory is fixed: its files can be written,
   --  but no entry added or removed.

   procedure Change_Directory (Path : String);
   --  Make the directory at Path the current directory. If there is no
   --  directory at Path, report why, and leave the current directory as
   --  it was.

   function Current_Directory_Name return String;
   --  The current directory as pwd writes it (#343), as a path that
   --  petal accepts anywhere: "//", the name of its root, then the path
   --  from the root, with "/" before each name.

   procedure List_Directory
     (Path    : String;
      Process : not null access procedure
        (Name         : String;
         Is_Directory : Boolean));
   --  Call Process with each entry of the directory at Path, or of the
   --  current directory if Path is "", for completion (#791). Nothing is
   --  called if there is no directory at Path that petal can open.

   procedure List_View_Kinds
     (Path    : String;
      Name    : String;
      Process : not null access procedure (Kind_Name : String));
   --  Call Process with the name of each archive kind that petal can view
   --  the ordinary file Name as, Name being in the directory at Path, or
   --  the current directory if Path is "", for completion after "NAME;"
   --  (#2027). Only kinds that have a viewer are given. If the file holds
   --  the signature of some of them (Rose.Kind_Names), only those are
   --  given, and otherwise all of them. That a file holds a kind's
   --  signature only suggests the kind: the view is still asked for.
   --  Nothing is called if there's no such file, or petal has no viewers.

   procedure List_Roots
     (Process : not null access procedure (Name : String));
   --  Call Process with the name of each named directory, such as home,
   --  for completion (#791).

   function Case_Hint (Path : String) return String;
   --  What goes after an error saying that there is nothing at Path: ""
   --  or "; did you mean 'P'?", with up to three paths P that differ
   --  from Path only in the case of its last name (#2030). Names match
   --  exactly (ADR 0042, section 1), so petal only suggests them.

   Home_Name : constant String := "home";
   --  The user's home directory, the first entry in the table, and the
   --  first current directory.

   function User_Cap return Rose.Capabilities.Capability;
   --  The User interface cap of the user petal was started for, or null
   --  if there is none. It is the session's: don't close a client of it.

   type List_Lookup is (List_Found, Not_A_List, Not_Readable);

   procedure Read_List_Type
     (Path   : String;
      Id     : out Interfaces.Unsigned_64;
      Result : out List_Lookup);
   --  The type id of the records of the list in the ordinary file at
   --  Path (#1743), from its header (ADR 0047, section 4): four words,
   --  each little-endian, the format word "RLS2", the type id's low and
   --  high words, and the length of the field table. Petal reads it
   --  through a reader of its own, which it closes. Not_A_List if the
   --  file is shorter than a header or starts with another word, and
   --  Not_Readable if Path isn't an ordinary file that petal can open,
   --  as a special file or a scheme's isn't. Id is 0 unless List_Found.

   procedure Set_Names_Server
     (Admin : Rose.Capabilities.Capability;
      Names : Rose.Capabilities.Capability);
   --  Keep the caps of the session's names server (#1396): Admin, its
   --  Directory_Names_Admin, and Names, its Directory_Names, which
   --  commands with the Files.Named_Directories role are given. Name each
   --  directory of the table there, read-only, as a Directory interface
   --  (ADR 0045, section 3), and name there each directory that is added
   --  to the table later. A name that the server refuses is reported.

   function Names_Server return Rose.Capabilities.Capability;
   --  The Directory_Names cap that Set_Names_Server kept, or null if
   --  there is no names server yet. It is the session's: don't delete it.

   function Views return String;
   --  The text of //system/views, the views that the interfaces declare
   --  (ADR 0048, section 5; #1343), which is read the first time it is
   --  asked for, and kept. "" if there is no such file.

   function With_Reason
     (Message : String;
      Failure : Ada.Exceptions.Exception_Occurrence)
      return String;
   --  Message, and then ": " and the reason that the server gave for the
   --  failed call Failure, if it gave one: the part of the generated
   --  client's message after the call's name (#2184).

end Petal.Session;
