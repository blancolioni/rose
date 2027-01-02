with Ada.Streams;
with Ada.Unchecked_Deallocation;

with Ada_Text_IO;

with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with System.Storage_Elements;

with Petal.Name_Case;

with Rose.Command_Line.Launch_Client;
with Rose.Content_Signatures;
with Rose.Kind_Names;
with Rose.Objects;
with Rose.Packages.Names;
with Rose.Packages.Versions;
with Rose.Words;

with Rose.Interfaces.Archives.Archive.Client;
with Rose.Interfaces.Common.Releasable_Removable;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.Directory_Names_Admin.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Fixed_Directory.Client;
with Rose.Interfaces.Files.Kinded_Directory.Client;
with Rose.Interfaces.Files.Scheme.Client;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Stream;
with Rose.Interfaces.Streams.Stream.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Transactional_Rewritable.Client;
with Rose.Interfaces.Streams.Writable;
with Rose.Interfaces.Streams.Writable.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Viewing_Kind_Table.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Packages.Installed.Client;
with Rose.Interfaces.Packages.Maintenance;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;

with Petal.Read;

package body Petal.Session is

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Interfaces.Files.Directory.File_Kind;
   use type System.Storage_Elements.Storage_Count;

   package Directory_Clients renames Rose.Interfaces.Files.Writable_Directory
     .Client;
   package Fixed_Clients renames Rose.Interfaces.Files.Fixed_Directory
     .Client;
   package File_Clients renames Rose.Interfaces.Files.Writable_File.Client;
   package Reader_Clients renames Rose.Interfaces.Streams.Releasable_Reader
     .Client;
   package Writer_Clients renames Rose.Interfaces.Streams.Releasable_Writer
     .Client;
   package Version_Clients renames
     Rose.Interfaces.Files.Transactional_Writable_File.Client;
   package Target_Clients renames
     Rose.Interfaces.Streams.Transactional_Rewritable.Client;
   package Kinded_Directory renames
     Rose.Interfaces.Files.Kinded_Writable_Directory;
   package Kinded_Clients renames
     Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
   package Read_Only_Clients renames
     Rose.Interfaces.Files.Kinded_Directory.Client;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   --  A directory that petal holds: a Writable_Directory; in system, a
   --  Fixed_Directory (ADR 0036), whose child directories are fixed too;
   --  or, in an archive, a Kinded_Directory, read-only, whose child
   --  directories are read-only too (ADR 0074, section 1). Only the
   --  client that matches Mode is open.

   --  A directory's client is on the heap, because the path of the
   --  current directory is copied from level to level, and a client is
   --  limited. Closing it deletes its caps, its Directory cap among them.

   --  A view of a file as an archive kind (ADR 0074, section 9) is the
   --  root of a read-only tree too. Its client also has the view, the
   --  file that the viewer gives, and the bank that petal launched the
   --  viewer against. Closing the client destroys the bank, which ends
   --  the view: its caps can be copied, so deleting them can't.

   type Directory_Mode is (Writable_Mode, Fixed_Mode, Read_Only_Mode);

   type Directory_Client is limited
      record
         Mode             : Directory_Mode := Writable_Mode;
         Writable_Client  : Directory_Clients.Writable_Directory_Client;
         Fixed_Client     : Fixed_Clients.Fixed_Directory_Client;
         Read_Only_Client : Read_Only_Clients.Kinded_Directory_Client;
         View_File        : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         View_Bank        : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      end record;

   type Directory_Access is access Directory_Client;

   procedure Free is
     new Ada.Unchecked_Deallocation (Directory_Client, Directory_Access);

   function Open_Directory
     (Cap  : Rose.Capabilities.Capability;
      Mode : Directory_Mode)
      return Directory_Access;
   --  A new client of Cap, the interface cap of the Writable_Directory,
   --  Fixed_Directory or Kinded_Directory interface that Mode names.

   function Is_Archive
     (Directory : Directory_Access;
      Index     : Positive)
      return Boolean;
   --  True if the kind of the ordinary file at Index is an archive, which
   --  is a read-only directory as well as a file (ADR 0074, section 1),
   --  so a path goes into it as into a directory.

   function Archive_Tree_Cap
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Capabilities.Capability;
   --  The interface cap of the Kinded_Directory interface of the archive
   --  at Index, the root of its tree. Raise Invocation_Error if the file
   --  can't give it.

   procedure Close_Directory (Directory : in out Directory_Access);
   --  Close Directory's client, which deletes petal's caps for it. If it
   --  is a view, destroy the view's bank too, which ends the view.

   function Open_View
     (Directory : Directory_Access;
      Index     : Positive;
      Name      : String;
      Kind      : Rose.Objects.Endpoint_Id)
      return Directory_Access;
   --  A view of the ordinary file Name, at Index in Directory, as Kind, an
   --  archive kind (ADR 0074, section 9): the viewer that the viewing
   --  table gives for Kind, launched against a new bank below petal's
   --  own, and given the file as its Source. The result is the root of
   --  the view's tree, read-only, and has the view and the bank. Null,
   --  with Path_Error saying why, if petal has no viewing table, Kind
   --  isn't an archive kind or has no viewer, or the viewer fails.

   function View_Base (Name : String) return String;
   --  The name of the file in Name, a name on a path: what comes before
   --  its ";", or all of it if it has none.

   function View_Kind (Name : String) return Rose.Objects.Endpoint_Id;
   --  The kind after the ";" of Name, a name on a path, which Parse_Path
   --  has checked, or 0 if it has no ";" and so isn't a view.

   Viewing_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The Viewing_Kind_Table that Set_Viewing kept, or null.

   Installed_Cap  : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Installed      : Rose.Interfaces.Packages.Installed.Client
     .Installed_Client;
   Installed_Open : Boolean := False;
   --  The packages server's Packages.Installed view of the system's
   --  layer that Set_Packages kept, or null, and a client of it, opened
   --  the first time it is needed (#2078).

   Layer_View_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The Packages.Installed view of the user's own layer that Set_Layer
   --  made, or null (#2083). Library roles are bound from it, if there
   --  is one, and from Installed_Cap if not.

   function Binding_Cap return Rose.Capabilities.Capability
   is (if Layer_View_Cap /= Rose.Capabilities.Null_Capability
       then Layer_View_Cap
       else Installed_Cap);
   --  What library roles are bound from.

   function Package_Installed_Library
     (Package_Name : String;
      Major        : String)
      return Rose.Capabilities.Capability;
   --  The library directory of the package Package_Name in Major, from
   --  the system's layer of packages, or the null cap if petal has no
   --  packages or the layer has no such major. The caller deletes it.

   function Has_Viewer (Kind : Rose.Objects.Endpoint_Id) return Boolean;
   --  True if petal has a viewing table and it gives a viewer for Kind.
   --  The table is only asked: nothing is launched.

   function Holds_Signature
     (Directory : Directory_Access;
      Index     : Positive;
      Kind      : Rose.Objects.Endpoint_Id)
      return Boolean;
   --  True if Kind has a signature (Rose.Kind_Names) and the ordinary file
   --  at Index in Directory holds it (#2027). Only the signature's window
   --  of the file is read. False if the file can't be read.

   function View_Hint
     (Directory : Directory_Access;
      Index     : Positive;
      Name      : String)
      return String;
   --  What to add to "'Name' is not a directory" for the ordinary file at
   --  Index in Directory (#2027): if the file holds the signature of an
   --  archive kind that has a viewer, the view that Name could have
   --  meant, and retype if Directory can be written; or else "". It only
   --  suggests: a path never goes into a file because of its contents
   --  (ADR 0074, section 9).

   procedure With_Directory
     (Path    : String;
      Process : not null access procedure (Target : Directory_Access));
   --  Call Process with the directory at Path, or the current directory if
   --  Path is "", and close what was opened to reach it. Nothing is called
   --  if there is no directory at Path that petal can open.

   --  Views that In_Directory opened to resolve a path for a command,
   --  which must last until the command has run: a file or directory in
   --  a view fails once the view ends. Release_Files closes those above
   --  View_Floor. Run_File raises the floor while it reads, so that the
   --  lines it runs don't end the view that the file is in.

   Max_Held_Views : constant := 8;
   Held_Views     : array (1 .. Max_Held_Views) of Directory_Access;
   Held_Count     : Natural := 0;
   View_Floor     : Natural := 0;

   procedure Hold_View (Directory : in out Directory_Access);
   --  Keep Directory, a view, until Release_Files, and make Directory
   --  null. If too many are held, close it now.

   procedure Release_Views (Mark : Natural);
   --  Close the held views above Mark, which ends them.

   function Entry_Index
     (Directory : Directory_Access;
      Name      : String)
      return Natural;
   --  The index of the entry Name in Directory, or 0 if there is none.

   procedure Find_Index
     (Directory : Directory_Access;
      Name      : String;
      Index     : out Natural;
      Answered  : out Boolean);
   --  Entry_Index, for a lookup that resolves a path: Index is 0 if Name
   --  is "". If Directory fails the call, Answered is False, Index is 0,
   --  and Path_Error says why: that the current directory has gone, if
   --  Directory is the current directory and doesn't answer at all
   --  (#2185).

   function Answers
     (Directory : Directory_Access;
      Name      : String := "")
      return Boolean;
   --  Whether a call to Directory still works. If not, Path_Error says
   --  so: that the current directory has gone if Directory is the
   --  current directory, and that Name can't be opened otherwise.

   procedure List_Entries
     (Target  : Directory_Access;
      Process : not null access procedure
        (Name         : String;
         Is_Directory : Boolean));
   --  Call Process with each entry of Target. A directory that fails
   --  while it is listed gives the entries before.

   procedure Add_Case_Matches
     (Target : Directory_Access;
      Name   : String;
      Prefix : String;
      Found  : in out Petal.Name_Case.Suggestions);
   --  Offer each entry of Target that is Name in another case, after
   --  Prefix, for a hint that there is no entry Name (#2030).

   procedure Add_Root_Matches
     (Name  : String;
      Found : in out Petal.Name_Case.Suggestions);
   --  Offer //ROOT for each named directory ROOT that is Name in another
   --  case (#2030).

   function Case_Hint
     (Target : Directory_Access;
      Name   : String;
      Prefix : String := "")
      return String;
   --  The hint for an error saying that Target has no entry Name: ""
   --  or "; did you mean ...?" (#2030).

   function Entry_Kind
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind;

   function Recorded_Kind
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id;
   --  The kind that Directory records for the ordinary file at Index (ADR
   --  0047, section 1), or 0 if Directory doesn't say.

   function Child_Directory
     (Directory : Directory_Access;
      Index     : Positive)
      return Directory_Access;
   --  A new client of the directory at Index in Directory, at the same
   --  rights, or null if Directory doesn't give it.

   function Read_Only_Child
     (Directory : Directory_Access;
      Index     : Positive)
      return Directory_Access;
   --  A new client of the Directory interface of the directory at Index
   --  in Directory, or null if it gives none. A directory in an archive
   --  is reached this way, and so is one linked in read-only, such as
   --  //system/media, which has no fixed or writable view (ADR 0078,
   --  section 2).

   function Entry_File
     (Directory : Directory_Access;
      Index     : Positive;
      Writable  : Boolean)
      return Rose.Capabilities.Capability;
   --  The interface cap of the ordinary file at Index: of its
   --  Writable_File interface if Writable, or else of its File interface.

   function Entry_Grant
     (Directory : Directory_Access;
      Index     : Positive;
      View      : Directory_View)
      return Rose.Capabilities.Capability;
   --  The interface cap of the directory at Index, as a command is
   --  granted it, narrowed to View: its Writable_Directory interface,
   --  which only a writable Directory has, its Fixed_Directory interface,
   --  or its Directory interface. The null cap if Directory can't give
   --  View.

   function Special_File_Cap
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Capabilities.Capability;
   --  The stream cap of the special file at Index. Its client isn't
   --  closed, so the cap stays.

   function Grant_Of
     (Directory : Directory_Access;
      View      : Directory_View)
      return Rose.Capabilities.Capability;
   --  Petal's own grant of Directory, narrowed to View: the cap of its
   --  Writable_Directory interface, or the null cap if it is fixed, of
   --  its Fixed_Directory interface, or of its Directory interface. The
   --  client keeps it.

   Max_Directories : constant := 16;
   Max_Name_Length : constant := 32;

   type Directory_Entry is
      record
         Name      : String (1 .. Max_Name_Length);
         Name_Last : Natural := 0;
         Directory : Directory_Access;
      end record;

   Directories     : array (1 .. Max_Directories) of Directory_Entry;
   Directory_Count : Natural := 0;

   function Root_Name (Root : Positive) return String
   is (Directories (Root).Name (1 .. Directories (Root).Name_Last));

   procedure Add_Entry
     (Name      : String;
      Directory : Directory_Access);
   --  Name Directory in the table, or report that the table is full and
   --  close it.

   function Find_Root (Name : String) return Natural;
   --  The index in the table of the directory called Name, or 0.

   function Find_Directory (Name : String) return Directory_Access;
   --  The directory called Name in the table, or null.

   Names_Admin : Rose.Interfaces.Files.Directory_Names_Admin.Client
     .Directory_Names_Admin_Client;
   Names_Cap   : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The session's names server (#1396), once Set_Names_Server has been
   --  called: a client of its Directory_Names_Admin, which petal alone
   --  holds, and the Directory_Names cap that commands are given.

   procedure Publish_Entry (Root : Positive);
   --  Name the directory at Root in the table in the names server, as a
   --  read-only Directory, if there is a names server. Set_Directory
   --  replaces a name that the server has already, so this is also how a
   --  change to the table would reach it.

   Session_User : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;

   Max_Found_Files : constant := 16;
   Found_Files     : Rose.Capabilities.Capability_Array (1 .. Max_Found_Files);
   Found_Count     : Natural := 0;
   --  The caps that Find_File and Find_Grant have returned, for
   --  Release_Files.

   procedure Keep_Found
     (Cap   : Rose.Capabilities.Capability;
      Found : out Boolean);
   --  Keep Cap for Release_Files. Found is False, and Cap is deleted, if
   --  there is no room for it.

   package Scheme_Clients renames Rose.Interfaces.Files.Scheme.Client;

   Max_Schemes     : constant := 4;
   Max_Scheme_Name : constant := 16;

   type Scheme_Record is
      record
         Name   : String (1 .. Max_Scheme_Name);
         Last   : Natural := 0;
         Client : Scheme_Clients.Scheme_Client;
      end record;

   Schemes      : array (1 .. Max_Schemes) of Scheme_Record;
   Scheme_Count : Natural := 0;
   --  The table of schemes (ADR 0057, section 1).

   function Find_Scheme (Word : String) return Natural;
   --  The index in the table of schemes of the scheme that Word starts
   --  with, before a ":" that comes before any "/", or 0 if it has none
   --  or the table doesn't have it.

   Max_Readers  : constant := 4;
   Readers      : array (1 .. Max_Readers)
     of Reader_Clients.Releasable_Reader_Client;
   Reader_Count : Natural := 0;
   --  The readers that Open_Reader has opened, for Release_Files.

   Max_Versions         : constant := 8;
   Max_File_Name_Length : constant := 64;
   --  As many versions as a directory makes at once, and its longest
   --  name.

   Max_Path_Length : constant := 256;

   Versions      : array (1 .. Max_Versions)
     of Version_Clients.Transactional_Writable_File_Client;
   Version_Count : Natural := 0;
   --  The versions that New_Version made, whose interface caps the
   --  command is given.

   Max_Targets  : constant := 4;
   Targets      : array (1 .. Max_Targets)
     of Target_Clients.Transactional_Rewritable_Client;
   Target_Count : Natural := 0;
   --  The targets that Open_Target opened on URLs (ADR 0057, section 7),
   --  whose interface caps the command is given.

   Redirected    : Boolean := False;
   Output_File   : Version_Clients.Transactional_Writable_File_Client;
   Output_Writer : Writer_Clients.Releasable_Writer_Client;
   Output_Name   : String (1 .. Max_Path_Length);
   Output_Last   : Natural := 0;
   --  The version that Redirect_Output made, which petal commits, the
   --  writer on it that the command is given, and the file's path.

   Package_State_Name : constant String := "package-state";
   --  The directory in home that holds each package's state (ADR 0040).

   Views_Path   : constant String := "//system/views";
   Views_Text   : String (1 .. 16_384);
   Views_Length : Natural := 0;
   Views_Read   : Boolean := False;
   --  The views that the interfaces declare, which init writes to
   --  //system/views, read once, when a command with a bound first runs
   --  (#1343).

   System_Name : constant String := "system";
   --  The system directory (ADR 0035), which petal has as a
   --  Fixed_Directory.

   Library_Name : constant String := "library";
   --  The library (ADR 0050): the entry of the system directory, and
   --  petal's name for it.

   Media_Name : constant String := "media";
   --  The USB sticks' file systems (ADR 0078, section 2): the entry of
   --  the system directory, read-only, and petal's name for it.

   Null_Directory_Name : constant String := "null-directory";
   --  The null directory (ADR 0040, section 5), in the system directory.

   function Open_Path
     (Root : Directory_Access;
      Path : String)
      return Directory_Access;
   --  A new client of the directory at Path below Root, such as
   --  language/raven, reached one name at a time, at the rights of each,
   --  or null if Root has no such directory (ADR 0077, section 9). The
   --  caller closes it.

   function Path_Grant
     (Root : Directory_Access;
      Path : String)
      return Rose.Capabilities.Capability;
   --  The read-only directory at Path below Root, as Open_Path finds it,
   --  or the null cap.
   --  The name of a package's directory in package-state and in the
   --  library: Package_Name in lower case, with "-" for "." (ADR 0040,
   --  section 2).

   --  The special files that are in use: a reader for an argument, or the
   --  output of a redirection. A special file isn't a version, so its
   --  output is never committed.

   Max_Special     : constant := 4;
   Special_Streams : array (1 .. Max_Special)
     of Rose.Interfaces.Streams.Stream.Client.Stream_Client;
   Special_Count   : Natural := 0;

   Special_Output : Boolean := False;
   Output_Stream  : Rose.Interfaces.Streams.Stream.Client.Stream_Client;

   Max_Depth : constant := 16;

   type Level_Entry is
      record
         Name      : String (1 .. Max_File_Name_Length);
         Name_Last : Natural := 0;
         Directory : Directory_Access;
      end record;
   --  A directory on a path: its name in the directory before it, and
   --  petal's client of it.

   type Level_Array is array (1 .. Max_Depth) of Level_Entry;

   Current_Root : Natural := 0;
   --  The root of the current directory, an index in Directories, or 0
   --  if there is no current directory.

   Levels : Level_Array;
   Depth  : Natural := 0;
   --  The path from the root to the current directory.

   procedure Close_Level (Item : in out Level_Entry);
   --  Delete petal's caps for the directory Item, which is no longer on
   --  a path that petal keeps.

   function Current_Directory return Directory_Access;
   --  The current directory, or null if there is none.

   --  Paths (ADR 0044).

   type Name_Entry is
      record
         Name : String (1 .. Max_File_Name_Length);
         Last : Natural := 0;
      end record;

   type Name_Array is array (1 .. Max_Depth) of Name_Entry;

   Error_Text : String (1 .. 400);
   Error_Last : Natural := 0;

   procedure Set_Error (Message : String);
   --  Keep Message for Path_Error.

   procedure Parse_Path
     (Path  : String;
      Root  : out Natural;
      Names : out Name_Array;
      Count : out Natural;
      Valid : out Boolean);
   --  The named directory that Path starts from, and the names on the
   --  path from it, with "." and ".." taken out: a path from the current
   --  directory starts with the names on its path. Valid is False, with
   --  Path_Error saying why, if Path is not a path (ADR 0044, section 5).

   procedure Walk
     (Root   : Positive;
      Names  : Name_Array;
      Count  : Natural;
      Opened : in out Level_Array;
      Keep   : out Natural;
      Target : out Directory_Access;
      Valid  : out Boolean;
      Fresh  : Boolean := False);
   --  Open the directories Names (1 .. Count) below Root. Keep is the
   --  number of them that the current directory's path has too, which
   --  aren't opened again: Opened (Keep + 1 .. Count) are the others, and
   --  Target is the last one, or Root itself. Valid is False, with
   --  Path_Error saying why and nothing left open, if one of them isn't
   --  a directory that petal can open. With Fresh, a directory of the
   --  current directory's path that has gone, as a USB stick's tree does
   --  when it is pulled out (ADR 0078, section 7), is opened again, so
   --  that cd to the same path works once the stick is back.

   procedure In_Directory
     (Path   : String;
      Action : not null access procedure
        (Directory : Directory_Access;
         Name      : String);
      Valid  : out Boolean);
   --  Call Action with the directory that the last name on Path is in,
   --  and that name, then close the directories opened to reach it. If
   --  Path is a named directory itself, such as //home, Directory is
   --  that directory and Name is "". Valid is False, with Path_Error
   --  saying why, and Action isn't called, if Path doesn't lead there.

   procedure Make_Version
     (Directory : Directory_Access;
      Name      : String;
      Version   : out Version_Clients.Transactional_Writable_File_Client;
      Result    : out Version_Lookup;
      Records   : Boolean := False);
   --  A version of the file Name in Directory, which is created first if
   --  there is no entry Name, for New_Version and Redirect_Output: a
   --  record file if Records, and the directory can make one, and
   --  otherwise an ordinary file. Version is opened only if Result is
   --  Version_Made.

   procedure Open_Kinded
     (Directory : Directory_Access;
      Method    : Rose.Objects.Endpoint_Id;
      Client    : out Kinded_Clients.Kinded_Writable_Directory_Client;
      Opened    : out Boolean);
   --  A client of Directory as a Kinded_Writable_Directory (ADR 0047)
   --  that has only the cap of the subprogram whose endpoint id is
   --  Method, Entry_Kind_Endpoint or Create_File_Of_Kind_Endpoint, which
   --  petal binds from Directory's writable interface. Petal holds a
   --  Writable_Directory client, and a client opened on its interface
   --  cap would delete that cap when it was closed. Opened is False, and
   --  Client isn't opened, if Directory is fixed or doesn't send the cap.

   function Create_Record_File
     (Directory : Directory_Access;
      Name      : String)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   --  Create the file Name in Directory as a file of Records.Sequence's
   --  kind (ADR 0047, section 1; #1317). Raise Invocation_Error if
   --  Directory can't.

   function Is_Record_File
     (Directory : Directory_Access;
      Index     : Positive)
      return Boolean;
   --  True if entry Index of Directory is a file of Records.Sequence's
   --  kind, and False if it isn't, or if Directory can't say.

   procedure Close_Version
     (Version : in out Version_Clients.Transactional_Writable_File_Client);
   --  Release Version, which drops what wasn't committed, and delete
   --  petal's caps for it. A version that is already gone is only closed.

   ----------------------
   -- Add_Case_Matches --
   ----------------------

   procedure Add_Case_Matches
     (Target : Directory_Access;
      Name   : String;
      Prefix : String;
      Found  : in out Petal.Name_Case.Suggestions)
   is

      procedure Offer (Entry_Name : String; Is_Directory : Boolean);

      -----------
      -- Offer --
      -----------

      procedure Offer (Entry_Name : String; Is_Directory : Boolean) is
         pragma Unreferenced (Is_Directory);
      begin
         if Entry_Name /= Name
           and then Petal.Name_Case.Same_Ignoring_Case (Entry_Name, Name)
         then
            Petal.Name_Case.Add (Found, Prefix & Entry_Name);
         end if;
      end Offer;

   begin
      if Name /= "" then
         List_Entries (Target, Offer'Access);
      end if;
   end Add_Case_Matches;

   -------------------
   -- Add_Directory --
   -------------------

   procedure Add_Directory
     (Name      : String;
      Directory : Rose.Capabilities.Capability)
   is
   begin
      Add_Entry (Name, Open_Directory (Directory, Writable_Mode));
   end Add_Directory;

   ---------------
   -- Add_Entry --
   ---------------

   procedure Add_Entry
     (Name      : String;
      Directory : Directory_Access)
   is
      Item_Directory : Directory_Access := Directory;
   begin
      if Directory_Count = Max_Directories
        or else Name'Length > Max_Name_Length
      then
         Ada_Text_IO.Put_Line ("petal: cannot name directory " & Name);
         Close_Directory (Item_Directory);
         return;
      end if;

      Directory_Count := Directory_Count + 1;
      declare
         Item : Directory_Entry renames Directories (Directory_Count);
      begin
         Item.Name_Last := Name'Length;
         Item.Name (1 .. Item.Name_Last) := Name;
         Item.Directory := Directory;
      end;
      Publish_Entry (Directory_Count);
   end Add_Entry;

   ----------------------
   -- Add_Root_Matches --
   ----------------------

   procedure Add_Root_Matches
     (Name  : String;
      Found : in out Petal.Name_Case.Suggestions)
   is
   begin
      for Root in 1 .. Directory_Count loop
         if Root_Name (Root) /= Name
           and then Petal.Name_Case.Same_Ignoring_Case
                      (Root_Name (Root), Name)
         then
            Petal.Name_Case.Add (Found, "//" & Root_Name (Root));
         end if;
      end loop;
   end Add_Root_Matches;

   ----------------
   -- Add_Scheme --
   ----------------

   procedure Add_Scheme
     (Name   : String;
      Scheme : Rose.Capabilities.Capability)
   is
   begin
      if Scheme = Rose.Capabilities.Null_Capability then
         return;
      elsif Scheme_Count = Max_Schemes
        or else Name'Length > Max_Scheme_Name
      then
         Rose.System_Calls.Delete_Cap (Scheme);
         return;
      end if;

      Scheme_Count := Scheme_Count + 1;
      declare
         Item : Scheme_Record renames Schemes (Scheme_Count);
      begin
         Item.Last := Name'Length;
         Item.Name (1 .. Item.Last) := Name;
         Scheme_Clients.Open (Item.Client, Scheme);
      end;
   end Add_Scheme;

   -------------
   -- Answers --
   -------------

   function Answers
     (Directory : Directory_Access;
      Name      : String := "")
      return Boolean
   is
   begin
      declare
         Entries : constant Natural :=
           (case Directory.Mode is
               when Writable_Mode  =>
                  Directory.Writable_Client.Entry_Count,
               when Fixed_Mode     =>
                  Directory.Fixed_Client.Entry_Count,
               when Read_Only_Mode =>
                  Directory.Read_Only_Client.Entry_Count);
         pragma Unreferenced (Entries);
      begin
         return True;
      end;
   exception
      when E : Invocation_Error =>

         --  The server's reason, such as media's "the stick has gone",
         --  comes in the error reply (#2184).

         if Directory = Current_Directory then
            declare
               Message : constant String :=
                 With_Reason ("", E);
            begin
               Set_Error
                 ("the current directory has gone"
                  & (if Message = "" then ""
                     else " (" & Message (Message'First + 2 .. Message'Last)
                          & ")")
                  & "; cd somewhere else");
            end;
         else
            Set_Error
              (With_Reason
                 ((if Name = "" then "cannot open the directory"
                   else "cannot open '" & Name & "'"), E));
         end if;
         return False;
   end Answers;

   ----------------------
   -- Archive_Tree_Cap --
   ----------------------

   function Archive_Tree_Cap
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Capabilities.Capability
   is

      --  The file's File cap is its kind's interface, which descends from
      --  Archives.Archive, whose Kinded_Directory ancestor is the root of
      --  its tree (ADR 0074, section 1). A client made by From_Cap asks
      --  for nothing until it is called, and isn't closed, which would
      --  delete the tree's cap: only the file's cap is deleted.

      File_Cap : constant Rose.Capabilities.Capability :=
        Entry_File (Directory, Index, Writable => False);
      Archive  : Rose.Interfaces.Archives.Archive.Client.Archive_Client :=
        Rose.Interfaces.Archives.Archive.Client.From_Cap (File_Cap);
      Tree     : Rose.Capabilities.Capability;
   begin
      Tree := Archive.Kinded_Directory_Cap;
      Rose.System_Calls.Delete_Cap (File_Cap);
      return Tree;
   exception
      when Invocation_Error =>
         Rose.System_Calls.Delete_Cap (File_Cap);
         raise;
   end Archive_Tree_Cap;

   ---------------
   -- Case_Hint --
   ---------------

   function Case_Hint
     (Target : Directory_Access;
      Name   : String;
      Prefix : String := "")
      return String
   is
      Found : Petal.Name_Case.Suggestions;
   begin
      Add_Case_Matches (Target, Name, Prefix, Found);
      return Petal.Name_Case.Hint (Found);
   end Case_Hint;

   ---------------
   -- Case_Hint --
   ---------------

   function Case_Hint (Path : String) return String is
      Last  : Natural := Path'Last;
      Slash : Natural := 0;
      Found : Petal.Name_Case.Suggestions;
   begin
      while Last >= Path'First and then Path (Last) = '/' loop
         Last := Last - 1;
      end loop;

      for I in reverse Path'First .. Last loop
         if Path (I) = '/' then
            Slash := I;
            exit;
         end if;
      end loop;

      if Last < Path'First then
         return "";
      elsif Slash = Path'First + 1 and then Path (Path'First) = '/' then
         Add_Root_Matches (Path (Slash + 1 .. Last), Found);
      else
         declare
            Directory : constant String :=
              (if Slash = 0 then "" else Path (Path'First .. Slash));
            Name      : constant String :=
              Path ((if Slash = 0 then Path'First else Slash + 1) .. Last);

            procedure Look (Target : Directory_Access);

            ----------
            -- Look --
            ----------

            procedure Look (Target : Directory_Access) is
            begin
               Add_Case_Matches (Target, Name, Directory, Found);
            end Look;

         begin
            With_Directory (Directory, Look'Access);
         end;
      end if;

      return Petal.Name_Case.Hint (Found);
   end Case_Hint;

   ----------------------
   -- Change_Directory --
   ----------------------

   procedure Change_Directory (Path : String) is
      Root   : Natural;
      Names  : Name_Array;
      Count  : Natural;
      Opened : Level_Array;
      Keep   : Natural;
      Target : Directory_Access;
      Valid  : Boolean;
   begin
      Parse_Path (Path, Root, Names, Count, Valid);
      if Valid then
         Walk (Root, Names, Count, Opened, Keep, Target, Valid,
               Fresh => True);
      end if;

      if not Valid then
         Ada_Text_IO.Put_Line ("petal: cd: " & Path_Error);
         return;
      end if;

      --  The directories that the two paths share stay open.

      for Item of Levels (Keep + 1 .. Depth) loop
         Close_Level (Item);
      end loop;

      Levels (Keep + 1 .. Count) := Opened (Keep + 1 .. Count);
      Depth := Count;
      Current_Root := Root;
   end Change_Directory;

   ---------------------
   -- Child_Directory --
   ---------------------

   function Child_Directory
     (Directory : Directory_Access;
      Index     : Positive)
      return Directory_Access
   is
   begin
      case Directory.Mode is
         when Writable_Mode =>
            declare
               Child : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   Directory.Writable_Client.Get_Writable_Directory (Index);
            begin
               if Child.Writable_Directory_Cap
                 = Rose.Capabilities.Null_Capability
               then
                  return Read_Only_Child (Directory, Index);
               end if;
               return Open_Directory
                 (Child.Writable_Directory_Cap, Writable_Mode);
            end;
         when Fixed_Mode =>
            declare
               Child : Rose.Interfaces.Files.Fixed_Directory
                 .Fixed_Directory_Object'Class :=
                   Directory.Fixed_Client.Get_Fixed_Directory (Index);
            begin
               if Child.Fixed_Directory_Cap
                 = Rose.Capabilities.Null_Capability
               then
                  return Read_Only_Child (Directory, Index);
               end if;
               return Open_Directory (Child.Fixed_Directory_Cap, Fixed_Mode);
            end;
         when Read_Only_Mode =>
            return Read_Only_Child (Directory, Index);
      end case;
   end Child_Directory;

   ---------------------
   -- Close_Directory --
   ---------------------

   procedure Close_Directory (Directory : in out Directory_Access) is
   begin
      if Directory /= null then
         case Directory.Mode is
            when Writable_Mode =>
               Directory_Clients.Close (Directory.Writable_Client);
            when Fixed_Mode =>
               Fixed_Clients.Close (Directory.Fixed_Client);
            when Read_Only_Mode =>
               Read_Only_Clients.Close (Directory.Read_Only_Client);
         end case;

         if Directory.View_File /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Directory.View_File);
         end if;

         --  Destroying a view's bank ends its viewer, and with it every
         --  cap of the view, wherever it was copied.

         if Directory.View_Bank /= Rose.Capabilities.Null_Capability then
            declare
               Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                 Rose.Interfaces.Storage.Bank.Client.From_Cap
                   (Directory.View_Bank);
            begin
               Bank.Destroy;
            exception
               when Invocation_Error =>
                  null;
            end;
            Rose.System_Calls.Delete_Cap (Directory.View_Bank);
         end if;

         Free (Directory);
      end if;
   end Close_Directory;

   -----------------
   -- Close_Level --
   -----------------

   procedure Close_Level (Item : in out Level_Entry) is
   begin
      Close_Directory (Item.Directory);
   end Close_Level;

   -------------------
   -- Close_Version --
   -------------------

   procedure Close_Version
     (Version : in out Version_Clients.Transactional_Writable_File_Client)
   is
   begin
      --  Closing a version releases it.

      Version_Clients.Close (Version);
   exception
      when Invocation_Error =>
         null;
   end Close_Version;

   ------------------------
   -- Create_Record_File --
   ------------------------

   function Create_Record_File
     (Directory : Directory_Access;
      Name      : String)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class
   is
      Kinded : Kinded_Clients.Kinded_Writable_Directory_Client;
      Opened : Boolean;
   begin
      Open_Kinded
        (Directory, Kinded_Directory.Create_File_Of_Kind_Endpoint,
         Kinded, Opened);
      if not Opened then
         raise Invocation_Error;
      end if;

      return File : constant Rose.Interfaces.Files.Writable_File
        .Writable_File_Object'Class :=
          Kinded.Create_File_Of_Kind
            (Name, Rose.Interfaces.Records.Sequence.Sequence_Interface)
      do
         Kinded_Clients.Close (Kinded);
      end return;
   exception
      when Invocation_Error =>
         Kinded_Clients.Close (Kinded);
         raise;
   end Create_Record_File;

   -----------------------
   -- Current_Directory --
   -----------------------

   function Current_Directory return Directory_Access is
   begin
      if Depth > 0 then
         return Levels (Depth).Directory;
      elsif Current_Root > 0 then
         return Directories (Current_Root).Directory;
      else
         return null;
      end if;
   end Current_Directory;

   --------------------------------
   -- Current_Directory_Is_Fixed --
   --------------------------------

   function Current_Directory_Is_Fixed return Boolean is
      Directory : constant Directory_Access := Current_Directory;
   begin
      return Directory /= null and then Directory.Mode = Fixed_Mode;
   end Current_Directory_Is_Fixed;

   ------------------------------------
   -- Current_Directory_Is_Read_Only --
   ------------------------------------

   function Current_Directory_Is_Read_Only return Boolean is
      Directory : constant Directory_Access := Current_Directory;
   begin
      return Directory /= null and then Directory.Mode = Read_Only_Mode;
   end Current_Directory_Is_Read_Only;

   ----------------------------
   -- Current_Directory_Name --
   ----------------------------

   function Current_Directory_Name return String is
      Result : String (1 .. Max_Name_Length + 2
                       + Max_Depth * (Max_File_Name_Length + 1));
      Last   : Natural := 0;

      procedure Add (Text : String);

      ---------
      -- Add --
      ---------

      procedure Add (Text : String) is
      begin
         Result (Last + 1 .. Last + Text'Length) := Text;
         Last := Last + Text'Length;
      end Add;

   begin
      if Current_Root = 0 then
         return "";
      end if;

      Add ("//" & Root_Name (Current_Root));
      for Item of Levels (1 .. Depth) loop
         Add ("/" & Item.Name (1 .. Item.Name_Last));
      end loop;
      return Result (1 .. Last);
   end Current_Directory_Name;

   -------------------
   -- Current_Grant --
   -------------------

   procedure Current_Grant
     (View  : Directory_View;
      Grant : out Rose.Capabilities.Capability;
      Found : out Boolean)
   is
      Directory : constant Directory_Access := Current_Directory;
   begin
      Grant := Rose.Capabilities.Null_Capability;
      if Directory = null then
         Set_Error ("there is no current directory");
      elsif not Answers (Directory) then

         --  Grant_Of gives the cap that petal's client of the directory
         --  keeps, and calls nothing, so the directory is asked whether
         --  it still answers: a command given one that has gone would
         --  fail on its first call, with a message about itself
         --  (#2185).

         null;
      else
         Grant := Grant_Of (Directory, View);
         if Grant = Rose.Capabilities.Null_Capability then
            Set_Error ("'" & Current_Directory_Name & "' "
                       & (if Directory.Mode = Read_Only_Mode
                          then "is read-only"
                          else "can't be written"));
         end if;
      end if;
      Found := Grant /= Rose.Capabilities.Null_Capability;
   exception
      when E : Invocation_Error =>
         Grant := Rose.Capabilities.Null_Capability;
         Found := False;
         Set_Error
           (With_Reason ("cannot open '" & Current_Directory_Name & "'", E));
   end Current_Grant;

   ---------------------
   -- End_Redirection --
   ---------------------

   procedure End_Redirection (Completed : Boolean) is
   begin
      if not Redirected then
         return;
      end if;

      if Special_Output then
         Rose.Interfaces.Streams.Stream.Client.Close (Output_Stream);
         Special_Output := False;
         Redirected := False;
         return;
      end if;

      --  Closing the writer releases it.

      begin
         Writer_Clients.Close (Output_Writer);
      exception
         when Invocation_Error =>
            null;
      end;

      if Completed then
         begin
            Output_File.Commit;
         exception
            when E : Invocation_Error =>
               Ada_Text_IO.Put_Line
                 (With_Reason
                    ("petal: cannot write '"
                     & Output_Name (1 .. Output_Last) & "'", E));
         end;
      end if;

      Close_Version (Output_File);
      Redirected := False;
   end End_Redirection;

   ----------------
   -- Entry_File --
   ----------------

   function Entry_File
     (Directory : Directory_Access;
      Index     : Positive;
      Writable  : Boolean)
      return Rose.Capabilities.Capability
   is
   begin
      --  Only the file's interface cap: its client isn't closed, so the
      --  cap stays, for the command. Each client has its own declaration,
      --  since GCC 16 refuses an if expression of these calls as a
      --  client's initial value (#1412).

      if Writable then
         case Directory.Mode is
            when Writable_Mode =>
               declare
                  Item : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class :=
                      Directory.Writable_Client.Get_Writable_File (Index);
               begin
                  return Item.Writable_File_Cap;
               end;
            when Fixed_Mode =>
               declare
                  Item : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class :=
                      Directory.Fixed_Client.Get_Writable_File (Index);
               begin
                  return Item.Writable_File_Cap;
               end;
            when Read_Only_Mode =>
               return Rose.Capabilities.Null_Capability;
         end case;
      end if;

      case Directory.Mode is
         when Writable_Mode =>
            declare
               Item : Rose.Interfaces.Files.File
                 .File_Object'Class :=
                   Directory.Writable_Client.Get_Ordinary_File (Index);
            begin
               return Item.File_Cap;
            end;
         when Fixed_Mode =>
            declare
               Item : Rose.Interfaces.Files.File
                 .File_Object'Class :=
                   Directory.Fixed_Client.Get_Ordinary_File (Index);
            begin
               return Item.File_Cap;
            end;
         when Read_Only_Mode =>
            declare
               Item : Rose.Interfaces.Files.File
                 .File_Object'Class :=
                   Directory.Read_Only_Client.Get_Ordinary_File (Index);
            begin
               return Item.File_Cap;
            end;
      end case;
   end Entry_File;

   -----------------
   -- Entry_Grant --
   -----------------

   function Entry_Grant
     (Directory : Directory_Access;
      Index     : Positive;
      View      : Directory_View)
      return Rose.Capabilities.Capability
   is
   begin
      --  A child of a fixed directory is fixed too, and a writable
      --  directory gives a fixed view of its child as well. A child of a
      --  read-only directory is read-only too.

      if Directory.Mode = Read_Only_Mode and then View /= Read_Only_View
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      case View is
         when Writable_View =>
            if Directory.Mode /= Writable_Mode then
               return Rose.Capabilities.Null_Capability;
            end if;

            declare
               Item : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   Directory.Writable_Client.Get_Writable_Directory (Index);
            begin
               return Item.Writable_Directory_Cap;
            end;

         when Fixed_View =>
            if Directory.Mode = Writable_Mode then
               declare
                  Item : Rose.Interfaces.Files.Fixed_Directory
                    .Fixed_Directory_Object'Class :=
                      Directory.Writable_Client.Get_Fixed_Directory (Index);
               begin
                  return Item.Fixed_Directory_Cap;
               end;
            else
               declare
                  Item : Rose.Interfaces.Files.Fixed_Directory
                    .Fixed_Directory_Object'Class :=
                      Directory.Fixed_Client.Get_Fixed_Directory (Index);
               begin
                  return Item.Fixed_Directory_Cap;
               end;
            end if;

         when Read_Only_View =>
            case Directory.Mode is
               when Writable_Mode =>
                  declare
                     Item : Rose.Interfaces.Files.Directory
                       .Directory_Object'Class :=
                         Directory.Writable_Client.Get_Directory (Index);
                  begin
                     return Item.Directory_Cap;
                  end;
               when Fixed_Mode =>
                  declare
                     Item : Rose.Interfaces.Files.Directory
                       .Directory_Object'Class :=
                         Directory.Fixed_Client.Get_Directory (Index);
                  begin
                     return Item.Directory_Cap;
                  end;
               when Read_Only_Mode =>
                  declare
                     Item : Rose.Interfaces.Files.Directory
                       .Directory_Object'Class :=
                         Directory.Read_Only_Client.Get_Directory (Index);
                  begin
                     return Item.Directory_Cap;
                  end;
            end case;
      end case;
   end Entry_Grant;

   -----------------
   -- Entry_Index --
   -----------------

   function Entry_Index
     (Directory : Directory_Access;
      Name      : String)
      return Natural
   is
   begin
      case Directory.Mode is
         when Writable_Mode =>
            return Directory.Writable_Client.Find_Entry (Name);
         when Fixed_Mode =>
            return Directory.Fixed_Client.Find_Entry (Name);
         when Read_Only_Mode =>
            return Directory.Read_Only_Client.Find_Entry (Name);
      end case;
   end Entry_Index;

   ----------------
   -- Entry_Kind --
   ----------------

   function Entry_Kind
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind
   is
   begin
      case Directory.Mode is
         when Writable_Mode =>
            return Directory.Writable_Client.Entry_File_Kind (Index);
         when Fixed_Mode =>
            return Directory.Fixed_Client.Entry_File_Kind (Index);
         when Read_Only_Mode =>
            return Directory.Read_Only_Client.Entry_File_Kind (Index);
      end case;
   end Entry_Kind;

   --------------------
   -- Find_Directory --
   --------------------

   function Find_Directory (Name : String) return Directory_Access is
      Root : constant Natural := Find_Root (Name);
   begin
      return (if Root = 0 then null else Directories (Root).Directory);
   end Find_Directory;

   ---------------
   -- Find_File --
   ---------------

   procedure Find_File
     (Path     : String;
      Writable : Boolean;
      File     : out Rose.Capabilities.Capability;
      Result   : out File_Lookup)
   is
      Kept : Boolean;

      Of_View : Boolean := False;
      --  True if File is a view's, which its directory's client keeps.

      procedure Look (Directory : Directory_Access; Name : String);

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Name : String) is
         Index    : Natural;
         Answered : Boolean;
      begin
         Find_Index (Directory, Name, Index, Answered);
         if not Answered then
            Result := Bad_Path;
            return;
         end if;

         --  A view is a file as well as a directory: the file of its kind
         --  that its viewer gave (ADR 0074, section 9). It is read-only.

         if Name = ""
           and then Directory.View_File /= Rose.Capabilities.Null_Capability
         then
            if Writable then
               Set_Error ("'" & Path & "' is read-only");
               Result := Bad_Path;
            else
               File := Directory.View_File;
               Of_View := True;
               Result := File_Found;
            end if;
         elsif Name = "" then
            Result := Not_A_File;
         elsif Index = 0 then
            Result := No_Such_File;
         elsif Entry_Kind (Directory, Index)
           /= Rose.Interfaces.Files.Directory.Ordinary_File
         then
            Result := Not_A_File;
         elsif Writable and then Directory.Mode = Read_Only_Mode then
            Set_Error ("'" & Path & "' is read-only");
            Result := Bad_Path;
         else
            File := Entry_File (Directory, Index, Writable);
            Result :=
              (if File = Rose.Capabilities.Null_Capability then No_Such_File
               else File_Found);
         end if;
      exception
         when Invocation_Error =>
            File := Rose.Capabilities.Null_Capability;
            Result := No_Such_File;
      end Look;

      Valid : Boolean;
   begin
      File := Rose.Capabilities.Null_Capability;
      Result := No_Such_File;

      In_Directory (Path, Look'Access, Valid);
      if not Valid then
         Result := Bad_Path;
      elsif Result = File_Found and then not Of_View then
         Keep_Found (File, Kept);
         if not Kept then
            File := Rose.Capabilities.Null_Capability;
            Result := No_Such_File;
         end if;
      end if;
   end Find_File;

   ----------------
   -- Find_Grant --
   ----------------

   procedure Find_Grant
     (Path  : String;
      View  : Directory_View;
      Grant : out Rose.Capabilities.Capability;
      Found : out Boolean)
   is
      Kept : Boolean := False;
      --  True if Grant is a cap of its own, for Release_Files.

      procedure Look (Directory : Directory_Access; Name : String);

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Name : String) is
         Index    : Natural;
         Answered : Boolean;
      begin
         if Directory.Mode = Read_Only_Mode and then View /= Read_Only_View
         then
            Set_Error ("'" & Path & "' is read-only");
            return;
         elsif View = Writable_View and then Directory.Mode = Fixed_Mode then
            Set_Error ("'" & Path & "' can't be written");
            return;
         end if;

         --  A named directory itself: petal's own grant, which it keeps.
         --  A view at the end of Path is held until Release_Files, and
         --  its grant with it.

         if Name = "" then
            Grant := Grant_Of (Directory, View);
            return;
         end if;

         Find_Index (Directory, Name, Index, Answered);
         if not Answered then
            null;
         elsif Index = 0 then
            Set_Error
              ("no directory named '" & Path & "'"
               & Case_Hint
                   (Directory, Name,
                    (if Path'Length > Name'Length
                       and then Path (Path'Last - Name'Length + 1
                                      .. Path'Last) = Name
                     then Path (Path'First .. Path'Last - Name'Length)
                     else "")));
         elsif Entry_Kind (Directory, Index)
           = Rose.Interfaces.Files.Directory.Ordinary_File
         then

            --  An archive is a directory as well as a file, read-only
            --  (ADR 0074, section 1). The grant is its tree's cap.

            if not Is_Archive (Directory, Index) then
               Set_Error ("'" & Path & "' is not a directory"
                          & View_Hint (Directory, Index, Name));
            elsif View /= Read_Only_View then
               Set_Error ("'" & Path & "' is read-only");
            else
               Grant := Archive_Tree_Cap (Directory, Index);
               Kept := True;
            end if;
         elsif Entry_Kind (Directory, Index)
           /= Rose.Interfaces.Files.Directory.Directory
         then
            Set_Error ("'" & Path & "' is not a directory");
         else
            Grant := Entry_Grant (Directory, Index, View);
            Kept := Grant /= Rose.Capabilities.Null_Capability;
            if not Kept then
               Set_Error ("cannot open '" & Path & "'");
            end if;
         end if;
      exception
         when E : Invocation_Error =>
            Grant := Rose.Capabilities.Null_Capability;
            Set_Error (With_Reason ("cannot open '" & Path & "'", E));
      end Look;

      Valid : Boolean;
   begin
      Grant := Rose.Capabilities.Null_Capability;
      In_Directory (Path, Look'Access, Valid);
      Found := Valid and then Grant /= Rose.Capabilities.Null_Capability;

      if Found and then Kept then
         Keep_Found (Grant, Found);
         if not Found then
            Grant := Rose.Capabilities.Null_Capability;
            Set_Error ("too many directories for one command");
         end if;
      end if;
   end Find_Grant;

   ----------------
   -- Find_Index --
   ----------------

   procedure Find_Index
     (Directory : Directory_Access;
      Name      : String;
      Index     : out Natural;
      Answered  : out Boolean)
   is
   begin
      Index := 0;
      Answered := True;
      if Name /= "" then
         Index := Entry_Index (Directory, Name);
      end if;
   exception
      when E : Invocation_Error =>

         --  The directory is asked again, so that one that refuses the
         --  name, but still answers, isn't said to have gone.

         Index := 0;
         Answered := False;
         if Answers (Directory, Name) then
            Set_Error (With_Reason ("cannot look up '" & Name & "'", E));
         end if;
   end Find_Index;

   ---------------
   -- Find_Root --
   ---------------

   function Find_Root (Name : String) return Natural is
   begin
      for I in 1 .. Directory_Count loop
         if Root_Name (I) = Name then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Root;

   -----------------
   -- Find_Scheme --
   -----------------

   function Find_Scheme (Word : String) return Natural is
      Colon : Natural := 0;

      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);

   begin
      for I in Word'Range loop
         exit when Word (I) = '/';
         if Word (I) = ':' then
            Colon := I;
            exit;
         end if;
      end loop;

      if Colon = 0 then
         return 0;
      end if;

      for Index in 1 .. Scheme_Count loop
         declare
            Item : Scheme_Record renames Schemes (Index);
            Same : Boolean := Colon - Word'First = Item.Last;
         begin
            if Same then
               for I in 1 .. Item.Last loop
                  if Lower (Word (Word'First + I - 1)) /= Item.Name (I) then
                     Same := False;
                     exit;
                  end if;
               end loop;
            end if;
            if Same then
               return Index;
            end if;
         end;
      end loop;

      return 0;
   end Find_Scheme;

   -------------------
   -- Get_Removable --
   -------------------

   procedure Get_Removable
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean)
   is
      Scheme : constant Natural := Find_Scheme (Path);
   begin
      Removable := Rose.Capabilities.Null_Capability;
      Found := False;

      if Scheme = 0 then
         Set_Error ("'" & Path & "': petal has no scheme for it");
         return;
      end if;

      --  The scheme's cap is given the whole word (ADR 0057, section 1).
      --  A URL's errors come when the command removes it, since resolving
      --  it doesn't wait for the far end (section 8).

      declare
         Result : Rose.Interfaces.Common.Releasable_Removable
           .Releasable_Removable_Object'Class :=
             Schemes (Scheme).Client.Get_Removable (Path);
      begin
         Removable := Result.Releasable_Removable_Cap;
         Found := True;
      end;
   exception
      when Invocation_Error =>
         Set_Error ("'" & Path & "': cannot be resolved");
   end Get_Removable;

   --------------
   -- Grant_Of --
   --------------

   function Grant_Of
     (Directory : Directory_Access;
      View      : Directory_View)
      return Rose.Capabilities.Capability
   is
   begin
      --  Narrowing is free: each view is an interface of the directory
      --  petal holds, whose client asks for its cap the first time and
      --  keeps it. The read-only grant is the cap of the directory's
      --  Directory interface, which has only the lookup operations (ADR
      --  0003, section 1).

      case View is
         when Writable_View =>
            return (if Directory.Mode = Writable_Mode
                    then Directory.Writable_Client.Writable_Directory_Cap
                    else Rose.Capabilities.Null_Capability);
         when Fixed_View =>
            return (case Directory.Mode is
                       when Writable_Mode  =>
                          Directory.Writable_Client.Fixed_Directory_Cap,
                       when Fixed_Mode     =>
                          Directory.Fixed_Client.Fixed_Directory_Cap,
                       when Read_Only_Mode =>
                          Rose.Capabilities.Null_Capability);
         when Read_Only_View =>
            return (case Directory.Mode is
                       when Writable_Mode  =>
                          Directory.Writable_Client.Directory_Cap,
                       when Fixed_Mode     =>
                          Directory.Fixed_Client.Directory_Cap,
                       when Read_Only_Mode =>
                          Directory.Read_Only_Client.Directory_Cap);
      end case;
   end Grant_Of;

   ----------------
   -- Has_Scheme --
   ----------------

   function Has_Scheme (Path : String) return Boolean is
   begin
      return Find_Scheme (Path) > 0;
   end Has_Scheme;

   ----------------
   -- Has_Viewer --
   ----------------

   function Has_Viewer (Kind : Rose.Objects.Endpoint_Id) return Boolean is
   begin
      if Viewing_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      declare

         --  The client of the table that petal keeps isn't closed, which
         --  would delete its cap. The viewer's launch cap is petal's own.

         Table  : Rose.Interfaces.Files.Viewing_Kind_Table.Client
           .Viewing_Kind_Table_Client :=
             Rose.Interfaces.Files.Viewing_Kind_Table.Client.From_Cap
               (Viewing_Cap);
         Viewer : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Table.View_For (Kind);
      begin
         Rose.Interfaces.Processes.Launch.Client.Close
           (Rose.Interfaces.Processes.Launch.Client.Launch_Client (Viewer));
         return True;
      end;
   exception
      when Invocation_Error =>
         return False;
   end Has_Viewer;

   ---------------
   -- Hold_View --
   ---------------

   procedure Hold_View (Directory : in out Directory_Access) is
   begin
      if Held_Count = Max_Held_Views then
         Close_Directory (Directory);
      else
         Held_Count := Held_Count + 1;
         Held_Views (Held_Count) := Directory;
         Directory := null;
      end if;
   end Hold_View;

   -----------------
   -- Holds_Files --
   -----------------

   function Holds_Files return Boolean is
   begin
      return Reader_Count > 0 or else Version_Count > 0
        or else Target_Count > 0 or else Held_Count > View_Floor;
   end Holds_Files;

   ---------------------
   -- Holds_Signature --
   ---------------------

   function Holds_Signature
     (Directory : Directory_Access;
      Index     : Positive;
      Kind      : Rose.Objects.Endpoint_Id)
      return Boolean
   is
      use type Ada.Streams.Stream_Element_Offset;

      File        : Rose.Interfaces.Files.File.Client.File_Client;
      Reader      : Rose.Interfaces.Streams.Seekable_Reader.Client
        .Seekable_Reader_Client;
      File_Open   : Boolean := False;
      Reader_Open : Boolean := False;
      Result      : Boolean;

      procedure Read
        (Offset : Rose.Words.Word_64;
         Data   : out String;
         Last   : out Natural);
      --  Read Data from Offset, in as many reads as the file takes.

      function Found is new Rose.Content_Signatures.Found (Read);

      ----------
      -- Read --
      ----------

      procedure Read
        (Offset : Rose.Words.Word_64;
         Data   : out String;
         Last   : out Natural)
      is
         Piece : Ada.Streams.Stream_Element_Array
           (1 .. Ada.Streams.Stream_Element_Offset (Data'Length));
         Got   : Ada.Streams.Stream_Element_Offset := 0;
      begin
         Reader.Seek (Offset);
         while Got < Piece'Last loop
            declare
               Part      : Ada.Streams.Stream_Element_Array
                 (1 .. Piece'Last - Got);
               Part_Last : Ada.Streams.Stream_Element_Offset;
            begin
               Reader.Read (Part, Part_Last);
               exit when Part_Last < Part'First;
               Piece (Got + 1 .. Got + Part_Last) := Part (1 .. Part_Last);
               Got := Got + Part_Last;
            end;
         end loop;

         Last := Data'First + Natural (Got) - 1;
         for I in 1 .. Got loop
            Data (Data'First + Natural (I) - 1) := Character'Val (Piece (I));
         end loop;
      end Read;

   begin
      if not Rose.Kind_Names.Has_Signature (Kind) then
         return False;
      end if;

      File.Open (Entry_File (Directory, Index, Writable => False));
      File_Open := True;

      declare
         Opened : Rose.Interfaces.Streams.Seekable_Reader
           .Seekable_Reader_Object'Class := File.Open_Seekable_Reader;
      begin
         Reader.Open (Opened.Seekable_Reader_Cap);
         Reader_Open := True;
      end;

      Result := Found (Rose.Kind_Names.Signature (Kind),
                       Rose.Words.Word_64 (File.Size));

      Reader_Open := False;
      Reader.Close;
      File_Open := False;
      File.Close;
      return Result;
   exception
      when Invocation_Error =>
         begin
            if Reader_Open then
               Reader.Close;
            end if;
         exception
            when Invocation_Error =>
               null;
         end;
         if File_Open then
            File.Close;
         end if;
         return False;
   end Holds_Signature;

   ---------------
   -- Home_Tree --
   ---------------

   function Home_Tree return Rose.Capabilities.Capability is
      Home : constant Directory_Access := Find_Directory (Home_Name);
   begin
      if Home = null or else Home.Mode /= Writable_Mode then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Home.Writable_Client.Tree_Cap;
   exception
      when Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Home_Tree;

   ------------------
   -- In_Directory --
   ------------------

   procedure In_Directory
     (Path   : String;
      Action : not null access procedure
        (Directory : Directory_Access;
         Name      : String);
      Valid  : out Boolean)
   is
      Root   : Natural;
      Names  : Name_Array;
      Count  : Natural;
      Opened : Level_Array;
      Keep   : Natural;
      Target : Directory_Access;
      Last   : Natural;
      Final  : Boolean := False;
      --  True if the last name on Path is a view, which Action is given
      --  as the directory, with the name "".
   begin
      Parse_Path (Path, Root, Names, Count, Valid);
      if not Valid then
         return;
      end if;

      Final := Count > 0
        and then View_Kind (Names (Count).Name (1 .. Names (Count).Last))
                   /= 0;
      Last := (if Count = 0 or else Final then Count else Count - 1);
      Walk (Root, Names, Last, Opened, Keep, Target, Valid);
      if not Valid then
         return;
      end if;

      begin
         if Count = 0 or else Final then
            Action (Target, "");
         else
            Action (Target, Names (Count).Name (1 .. Names (Count).Last));
         end if;
      exception
         when others =>
            for Item of Opened (Keep + 1 .. Last) loop
               Close_Level (Item);
            end loop;
            raise;
      end;

      --  What Action found in a view fails once the view ends, so the
      --  views opened on the way are held until Release_Files.

      for Item of Opened (Keep + 1 .. Last) loop
         if Item.Directory.View_Bank /= Rose.Capabilities.Null_Capability
         then
            Hold_View (Item.Directory);
         else
            Close_Level (Item);
         end if;
      end loop;
   end In_Directory;

   ----------------
   -- Is_Archive --
   ----------------

   function Is_Archive
     (Directory : Directory_Access;
      Index     : Positive)
      return Boolean
   is (Rose.Kind_Names.Is_Archive_Kind (Recorded_Kind (Directory, Index)));

   --------------------
   -- Is_Record_File --
   --------------------

   function Is_Record_File
     (Directory : Directory_Access;
      Index     : Positive)
      return Boolean
   is
      Kinded : Kinded_Clients.Kinded_Writable_Directory_Client;
      Opened : Boolean;
      Result : Boolean := False;
   begin
      Open_Kinded
        (Directory, Kinded_Directory.Entry_Kind_Endpoint, Kinded, Opened);
      if Opened then
         begin
            Result := Kinded.Entry_Kind (Index)
              = Rose.Interfaces.Records.Sequence.Sequence_Interface;
         exception
            when Invocation_Error =>
               Result := False;
         end;
         Kinded_Clients.Close (Kinded);
      end if;
      return Result;
   end Is_Record_File;

   ----------------
   -- Keep_Found --
   ----------------

   procedure Keep_Found
     (Cap   : Rose.Capabilities.Capability;
      Found : out Boolean)
   is
   begin
      Found := Found_Count < Max_Found_Files;
      if Found then
         Found_Count := Found_Count + 1;
         Found_Files (Found_Count) := Cap;
      else
         Rose.System_Calls.Delete_Cap (Cap);
      end if;
   end Keep_Found;

   --------------------
   -- List_Directory --
   --------------------

   procedure List_Directory
     (Path    : String;
      Process : not null access procedure
        (Name         : String;
         Is_Directory : Boolean))
   is

      procedure List (Target : Directory_Access);

      ----------
      -- List --
      ----------

      procedure List (Target : Directory_Access) is
      begin
         List_Entries (Target, Process);
      end List;

   begin
      With_Directory (Path, List'Access);
   end List_Directory;

   ------------------
   -- List_Entries --
   ------------------

   procedure List_Entries
     (Target  : Directory_Access;
      Process : not null access procedure
        (Name         : String;
         Is_Directory : Boolean))
   is
      Entries : Natural;
   begin
      Entries :=
        (case Target.Mode is
            when Writable_Mode  => Target.Writable_Client.Entry_Count,
            when Fixed_Mode     => Target.Fixed_Client.Entry_Count,
            when Read_Only_Mode => Target.Read_Only_Client.Entry_Count);

      --  An archive is listed as the file it is, though a path goes
      --  into it: completion completes its name as a file's.

      for Index in 1 .. Entries loop
         declare
            Name : constant String :=
              (case Target.Mode is
                  when Writable_Mode  =>
                     Target.Writable_Client.Entry_Name (Index),
                  when Fixed_Mode     =>
                     Target.Fixed_Client.Entry_Name (Index),
                  when Read_Only_Mode =>
                     Target.Read_Only_Client.Entry_Name (Index));
         begin
            Process (Name, Entry_Kind (Target, Index)
                             = Rose.Interfaces.Files.Directory.Directory);
         end;
      end loop;
   exception
      when Invocation_Error =>
         null;
   end List_Entries;

   ----------------
   -- List_Roots --
   ----------------

   procedure List_Roots
     (Process : not null access procedure (Name : String))
   is
   begin
      for Root in 1 .. Directory_Count loop
         Process (Root_Name (Root));
      end loop;
   end List_Roots;

   ---------------------
   -- List_View_Kinds --
   ---------------------

   procedure List_View_Kinds
     (Path    : String;
      Name    : String;
      Process : not null access procedure (Kind_Name : String))
   is

      procedure Offer (Target : Directory_Access);
      --  Call Process with the kinds that Target's file Name can be
      --  viewed as.

      -----------
      -- Offer --
      -----------

      procedure Offer (Target : Directory_Access) is
         Index : constant Natural := Entry_Index (Target, Name);
         Any   : Boolean := False;

         procedure Offer_Held (Kind : Rose.Objects.Endpoint_Id);
         --  Offer Kind if it has a viewer and the file holds its
         --  signature.

         procedure Offer_Viewed (Kind : Rose.Objects.Endpoint_Id);
         --  Offer Kind if it has a viewer.

         ----------------
         -- Offer_Held --
         ----------------

         procedure Offer_Held (Kind : Rose.Objects.Endpoint_Id) is
         begin
            if Has_Viewer (Kind)
              and then Holds_Signature (Target, Index, Kind)
            then
               Any := True;
               Process (Rose.Kind_Names.Kind_Name (Kind));
            end if;
         end Offer_Held;

         ------------------
         -- Offer_Viewed --
         ------------------

         procedure Offer_Viewed (Kind : Rose.Objects.Endpoint_Id) is
         begin
            if Has_Viewer (Kind) then
               Process (Rose.Kind_Names.Kind_Name (Kind));
            end if;
         end Offer_Viewed;

      begin
         if Index = 0
           or else Entry_Kind (Target, Index)
                     /= Rose.Interfaces.Files.Directory.Ordinary_File
         then
            return;
         end if;

         Rose.Kind_Names.Iterate_Archive_Kinds (Offer_Held'Access);
         if not Any then
            Rose.Kind_Names.Iterate_Archive_Kinds (Offer_Viewed'Access);
         end if;
      exception
         when Invocation_Error =>
            null;
      end Offer;

   begin
      if Viewing_Cap /= Rose.Capabilities.Null_Capability then
         With_Directory (Path, Offer'Access);
      end if;
   end List_View_Kinds;

   ------------------
   -- Make_Version --
   ------------------

   procedure Make_Version
     (Directory : Directory_Access;
      Name      : String;
      Version   : out Version_Clients.Transactional_Writable_File_Client;
      Result    : out Version_Lookup;
      Records   : Boolean := False)
   is
      Index : Natural;
   begin
      if Name = "" then
         Result := Not_A_Version_File;
         return;
      end if;

      Index := Entry_Index (Directory, Name);
      if Index /= 0
        and then Entry_Kind (Directory, Index)
          /= Rose.Interfaces.Files.Directory.Ordinary_File
      then
         Result := Not_A_Version_File;
         return;
      end if;

      --  Nothing in an archive can be written (ADR 0074, section 3).

      if Directory.Mode = Read_Only_Mode then
         Set_Error ("'" & Name & "' is read-only");
         Result := Bad_Path;
         return;
      end if;

      --  A file can't be created in system (ADR 0036).

      if Index = 0 and then Directory.Mode /= Writable_Mode then
         Result := No_Version;
         return;
      end if;

      declare
         Saved_Name : constant String := Name;
         --  Name is copied first: a call puts its text in the invoke
         --  buffer, where it may already be.

         function Target_File
           return Rose.Interfaces.Files.Writable_File
             .Writable_File_Object'Class;
         --  The file Name, made first if there is no entry Name (ADR 0027):
         --  a record file for Records (#1317), or, if Directory can't make
         --  one, an ordinary file, as it was before files had kinds.

         -----------------
         -- Target_File --
         -----------------

         function Target_File
           return Rose.Interfaces.Files.Writable_File
             .Writable_File_Object'Class
         is
         begin
            if Index = 0 then
               if Records then
                  begin
                     return Create_Record_File (Directory, Saved_Name);
                  exception
                     when Invocation_Error =>
                        null;
                  end;
               end if;
               return Directory.Writable_Client.Create_File (Saved_Name);
            elsif Directory.Mode = Writable_Mode then
               return Directory.Writable_Client.Get_Writable_File (Index);
            else
               return Directory.Fixed_Client.Get_Writable_File (Index);
            end if;
         end Target_File;

         Target : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class :=
           Target_File;
      begin
         if Target.Writable_File_Cap = Rose.Capabilities.Null_Capability then
            Result := No_Version;
            return;
         end if;

         --  The file's New_Version (ADR 0026). Petal only needs the
         --  version, so its client of the file is closed.

         declare
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                Target.New_Version;
         begin
            Version_Clients.Open
              (Version, New_Version.Transactional_Writable_File_Cap);
         end;
         File_Clients.Close (File_Clients.Writable_File_Client (Target));
      end;
      Result := Version_Made;
   exception
      when Invocation_Error =>
         Result := No_Version;
   end Make_Version;

   ------------------
   -- Names_Server --
   ------------------

   function Names_Server return Rose.Capabilities.Capability is
   begin
      return Names_Cap;
   end Names_Server;

   -----------------
   -- New_Version --
   -----------------

   procedure New_Version
     (Path   : String;
      File   : out Rose.Capabilities.Capability;
      Result : out Version_Lookup)
   is
      procedure Make (Directory : Directory_Access; Name : String);

      ----------
      -- Make --
      ----------

      procedure Make (Directory : Directory_Access; Name : String) is
      begin
         Make_Version
           (Directory, Name, Versions (Version_Count + 1), Result);
      end Make;

      Valid : Boolean;
   begin
      File := Rose.Capabilities.Null_Capability;
      Result := No_Version;

      if Version_Count = Max_Versions then
         return;
      end if;

      --  A version starts as a copy of the file. A command that replaces
      --  it opens the version with Rewrite, and one that adds to it with
      --  Append (ADR 0009, section 4).

      In_Directory (Path, Make'Access, Valid);
      if not Valid then
         Result := Bad_Path;
      elsif Result = Version_Made then
         Version_Count := Version_Count + 1;
         File := Versions (Version_Count).Transactional_Writable_File_Cap;
      end if;
   end New_Version;

   --------------------
   -- Open_Directory --
   --------------------

   function Open_Directory
     (Cap  : Rose.Capabilities.Capability;
      Mode : Directory_Mode)
      return Directory_Access
   is
      Result : constant Directory_Access := new Directory_Client;
   begin
      Result.Mode := Mode;
      case Mode is
         when Writable_Mode =>
            Directory_Clients.Open (Result.Writable_Client, Cap);
         when Fixed_Mode =>
            Fixed_Clients.Open (Result.Fixed_Client, Cap);
         when Read_Only_Mode =>
            Read_Only_Clients.Open (Result.Read_Only_Client, Cap);
      end case;
      return Result;
   end Open_Directory;

   -----------------
   -- Open_Kinded --
   -----------------

   procedure Open_Kinded
     (Directory : Directory_Access;
      Method    : Rose.Objects.Endpoint_Id;
      Client    : out Kinded_Clients.Kinded_Writable_Directory_Client;
      Opened    : out Boolean)
   is
      No_Cap : constant Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Cap    : Rose.Capabilities.Capability := No_Cap;

      function Only (Id : Rose.Objects.Endpoint_Id)
        return Rose.Capabilities.Capability
      is (if Id = Method then Cap else No_Cap);

   begin
      Opened := False;
      if Directory.Mode = Writable_Mode then
         Cap := Rose.System_Calls.Bound_Cap
           (Directory.Writable_Client.Get_Interface_Cap, Method);
      end if;
      if Cap = No_Cap then
         return;
      end if;

      Kinded_Clients.Open_Cap_Set
        (Client,
         Entry_Count            => No_Cap,
         Entry_Name             => No_Cap,
         Entry_Kind_Of          => No_Cap,
         Find_Entry             => No_Cap,
         Get_Branch             => No_Cap,
         Get_Leaf               => No_Cap,
         Created                => No_Cap,
         Modified               => No_Cap,
         Entry_File_Kind        => No_Cap,
         Entry_Size             => No_Cap,
         Entry_Created          => No_Cap,
         Entry_Modified         => No_Cap,
         Get_Ordinary_File      => No_Cap,
         Get_Directory          => No_Cap,
         Get_Special_Reader     => No_Cap,
         Get_Writable_File      => No_Cap,
         Get_Fixed_Directory    => No_Cap,
         Get_Special_File       => No_Cap,
         Get_Writable_Directory => No_Cap,
         Create_File            => No_Cap,
         Create_Directory       => No_Cap,
         Rename                 => No_Cap,
         Delete_File            => No_Cap,
         Delete_Directory       => No_Cap,
         Add_Special_File       => No_Cap,
         Entry_Kind             =>
           Only (Kinded_Directory.Entry_Kind_Endpoint),
         Create_File_Of_Kind    =>
           Only (Kinded_Directory.Create_File_Of_Kind_Endpoint));
      Opened := True;
   end Open_Kinded;

   ---------------
   -- Open_Path --
   ---------------

   function Open_Path
     (Root : Directory_Access;
      Path : String)
      return Directory_Access
   is
      Current : Directory_Access := null;
      First   : Positive := Path'First;
   begin
      if Root = null or else Path'Length = 0 then
         return null;
      end if;

      loop
         declare
            Slash  : Natural := 0;
         begin
            for I in First .. Path'Last loop
               if Path (I) = '/' then
                  Slash := I;
                  exit;
               end if;
            end loop;

            declare
               Name   : constant String :=
                 Path (First .. (if Slash = 0 then Path'Last else Slash - 1));
               Parent : constant Directory_Access :=
                 (if Current = null then Root else Current);
               Index  : constant Natural :=
                 (if Name'Length = 0 then 0 else Entry_Index (Parent, Name));
               Next   : Directory_Access := null;
            begin
               if Index /= 0
                 and then Entry_Kind (Parent, Index)
                   = Rose.Interfaces.Files.Directory.Directory
               then
                  Next := Child_Directory (Parent, Index);
               end if;
               if Current /= null then
                  Close_Directory (Current);
               end if;
               Current := Next;
            end;

            if Current = null or else Slash = 0 then
               return Current;
            end if;
            First := Slash + 1;
         end;
      end loop;
   exception
      when Invocation_Error =>
         Close_Directory (Current);
         return null;
   end Open_Path;

   -----------------
   -- Open_Reader --
   -----------------

   procedure Open_Reader
     (Path   : String;
      Reader : out Rose.Capabilities.Capability;
      Result : out File_Lookup)
   is
      procedure Look (Directory : Directory_Access; Name : String);

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Name : String) is
         Index    : Natural;
         Answered : Boolean;
         Kind     : Rose.Interfaces.Files.Directory.File_Kind;
      begin
         Find_Index (Directory, Name, Index, Answered);
         if not Answered then
            Result := Bad_Path;
            return;
         end if;

         --  A view's file gives a reader of the bytes it views (ADR 0074,
         --  section 9). The view keeps its cap, so the client made from
         --  it isn't closed.

         if Name = ""
           and then Directory.View_File /= Rose.Capabilities.Null_Capability
         then
            declare
               File : Rose.Interfaces.Files.File.Client.File_Client :=
                 Rose.Interfaces.Files.File.Client.From_Cap
                   (Directory.View_File);
               New_Reader : Rose.Interfaces.Streams.Releasable_Reader
                 .Releasable_Reader_Object'Class := File.Open_Reader;
            begin
               Reader_Count := Reader_Count + 1;
               Reader_Clients.Open
                 (Readers (Reader_Count), New_Reader.Releasable_Reader_Cap);
            end;
            Reader := Readers (Reader_Count).Get_Read_Cap;
            Result := File_Found;
            return;
         elsif Name = "" then
            Result := Not_A_File;
            return;
         elsif Index = 0 then
            Result := No_Such_File;
            return;
         end if;

         Kind := Entry_Kind (Directory, Index);

         --  A special file gives the reader of its Stream, which isn't
         --  released afterwards, since petal didn't open it (ADR 0035,
         --  section 5).

         if Kind = Rose.Interfaces.Files.Directory.Special_File then
            if Special_Count = Max_Special then
               Result := No_Such_File;
               return;
            end if;

            declare
               Special : constant Rose.Capabilities.Capability :=
                 Special_File_Cap (Directory, Index);
            begin
               if Special = Rose.Capabilities.Null_Capability then
                  Result := No_Such_File;
                  return;
               end if;
               Special_Count := Special_Count + 1;
               Rose.Interfaces.Streams.Stream.Client.Open
                 (Special_Streams (Special_Count), Special);
            end;
            Reader := Special_Streams (Special_Count).Get_Read_Cap;
            Result := File_Found;
            return;
         end if;

         if Kind /= Rose.Interfaces.Files.Directory.Ordinary_File then
            Result := Not_A_File;
            return;
         end if;

         --  Petal only needs the reader, so its client of the file is
         --  closed, which deletes its caps.

         declare
            File : Rose.Interfaces.Files.File.Client.File_Client;
         begin
            Rose.Interfaces.Files.File.Client.Open
              (File, Entry_File (Directory, Index, Writable => False));
            declare
               New_Reader : Rose.Interfaces.Streams.Releasable_Reader
                 .Releasable_Reader_Object'Class := File.Open_Reader;
            begin
               Reader_Count := Reader_Count + 1;
               Reader_Clients.Open
                 (Readers (Reader_Count), New_Reader.Releasable_Reader_Cap);
            end;
            Rose.Interfaces.Files.File.Client.Close (File);
         exception
            when Invocation_Error =>
               Rose.Interfaces.Files.File.Client.Close (File);
               Result := No_Such_File;
               return;
         end;

         Reader := Readers (Reader_Count).Get_Read_Cap;
         Result := File_Found;
      exception
         when Invocation_Error =>
            Reader := Rose.Capabilities.Null_Capability;
            Result := No_Such_File;
      end Look;

      Valid  : Boolean;
      Scheme : constant Natural := Find_Scheme (Path);
   begin
      Reader := Rose.Capabilities.Null_Capability;
      Result := No_Such_File;

      if Reader_Count = Max_Readers then
         return;
      end if;

      --  A word with a scheme in the table is resolved by the scheme's
      --  cap, which is given the whole word (ADR 0057, section 1), and a
      --  reader is opened on what it gives. A URL's errors come at the
      --  command's first Read, as its reader doesn't wait for the far end
      --  (ADR 0057, section 4).

      if Scheme > 0 then
         declare
            Resolved : Boolean := False;
         begin
            declare
               Readable : Rose.Interfaces.Streams.Readable
                 .Readable_Object'Class :=
                   Schemes (Scheme).Client.Get_Readable (Path);
               Source   : Rose.Interfaces.Streams.Readable.Client
                 .Readable_Client;
            begin
               Resolved := True;
               Rose.Interfaces.Streams.Readable.Client.Open
                 (Source, Readable.Readable_Cap);
               declare
                  New_Reader : Rose.Interfaces.Streams.Releasable_Reader
                    .Releasable_Reader_Object'Class := Source.Open_Reader;
               begin
                  Reader_Count := Reader_Count + 1;
                  Reader_Clients.Open
                    (Readers (Reader_Count),
                     New_Reader.Releasable_Reader_Cap);
               end;
               Rose.Interfaces.Streams.Readable.Client.Close (Source);
            exception
               when Invocation_Error =>
                  Rose.Interfaces.Streams.Readable.Client.Close (Source);
                  raise;
            end;
            Reader := Readers (Reader_Count).Get_Read_Cap;
            Result := File_Found;
         exception
            when Invocation_Error =>
               Set_Error
                 ("'" & Path & "': "
                  & (if Resolved then "cannot be read"
                     else "cannot be resolved"));
               Result := Bad_Path;
         end;
         return;
      end if;

      In_Directory (Path, Look'Access, Valid);
      if not Valid then
         Result := Bad_Path;
      end if;
   end Open_Reader;

   -----------------
   -- Open_Target --
   -----------------

   procedure Open_Target
     (Path   : String;
      Target : out Rose.Capabilities.Capability;
      Result : out Version_Lookup)
   is
      Scheme   : constant Natural := Find_Scheme (Path);
      Resolved : Boolean := False;
   begin
      Target := Rose.Capabilities.Null_Capability;
      Result := No_Version;

      if Scheme = 0 then
         return;
      elsif Target_Count = Max_Targets then
         Set_Error ("'" & Path & "': too many URLs to write at once");
         Result := Bad_Path;
         return;
      end if;

      --  The scheme's cap is given the whole word (ADR 0057, section 1),
      --  and a target is opened on what it gives. A URL's errors come
      --  when the command rewrites or commits the target, since opening
      --  it doesn't wait for the far end (section 7).

      declare
         Writable    : Rose.Interfaces.Streams.Writable.Writable_Object'Class
           := Schemes (Scheme).Client.Get_Writable (Path);
         Destination : Rose.Interfaces.Streams.Writable.Client
           .Writable_Client;
      begin
         Resolved := True;
         Rose.Interfaces.Streams.Writable.Client.Open
           (Destination, Writable.Writable_Cap);
         declare
            New_Target : Rose.Interfaces.Streams.Transactional_Rewritable
              .Transactional_Rewritable_Object'Class :=
                Destination.Open_Target;
         begin
            Target_Count := Target_Count + 1;
            Target_Clients.Open
              (Targets (Target_Count),
               New_Target.Transactional_Rewritable_Cap);
         end;
         Rose.Interfaces.Streams.Writable.Client.Close (Destination);
      exception
         when Invocation_Error =>
            Rose.Interfaces.Streams.Writable.Client.Close (Destination);
            raise;
      end;

      Target := Targets (Target_Count).Transactional_Rewritable_Cap;
      Result := Version_Made;
   exception
      when Invocation_Error =>
         Set_Error
           ("'" & Path & "': "
            & (if Resolved then "cannot be written"
               else "cannot be resolved"));
         Result := Bad_Path;
   end Open_Target;

   ---------------
   -- Open_View --
   ---------------

   function Open_View
     (Directory : Directory_Access;
      Index     : Positive;
      Name      : String;
      Kind      : Rose.Objects.Endpoint_Id)
      return Directory_Access
   is
      Label  : constant String :=
        Name & ";" & Rose.Kind_Names.Kind_Name (Kind);
      Source : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Bank   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      View   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Viewer_Found : Boolean := False;
      Result : Directory_Access;

      procedure Drop;
      --  Delete the caps made so far, and destroy the bank, which ends
      --  the viewer if it was launched.

      procedure Launch;
      --  Launch the viewer against a new bank below petal's own, and ask
      --  it for the view of Source.

      ----------
      -- Drop --
      ----------

      procedure Drop is
      begin
         if Source /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Source);
         end if;
         if View /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (View);
         end if;
         if Bank /= Rose.Capabilities.Null_Capability then
            declare
               Client : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                 Rose.Interfaces.Storage.Bank.Client.From_Cap (Bank);
            begin
               Client.Destroy;
            exception
               when Invocation_Error =>
                  null;
            end;
            Rose.System_Calls.Delete_Cap (Bank);
         end if;
      end Drop;

      ------------
      -- Launch --
      ------------

      procedure Launch is

         --  Clients made by From_Cap of caps that petal keeps aren't
         --  closed, which would delete those caps.

         Table : Rose.Interfaces.Files.Viewing_Kind_Table.Client
           .Viewing_Kind_Table_Client :=
             Rose.Interfaces.Files.Viewing_Kind_Table.Client.From_Cap
               (Viewing_Cap);
         Own   : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
           Rose.Interfaces.Storage.Bank.Client.From_Cap
             (Rose.System_Calls.Own_Bank.Cap);
         Viewer : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Table.View_For (Kind);
         Endpoint : Rose.Capabilities.Capability;
         Call     : Rose.Command_Line.Launch_Client.Launch_Call;
      begin
         Viewer_Found := True;

         declare
            Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
              Own.Create_Sub_Bank (0, 0);
         begin
            Bank := Sub.Bank_Cap;
         end;

         Endpoint :=
           (if Bank = Rose.Capabilities.Null_Capability
            then Rose.Capabilities.Null_Capability
            else Viewer.Launch_Command (Bank));
         Rose.Interfaces.Processes.Launch.Client.Close
           (Rose.Interfaces.Processes.Launch.Client.Launch_Client (Viewer));
         if Endpoint = Rose.Capabilities.Null_Capability then
            return;
         end if;

         --  A viewer takes the file as its Source, and gives its view as
         --  its first result (ADR 0074, section 9).

         begin
            Rose.Command_Line.Launch_Client.Start (Call, Endpoint);
            Rose.Command_Line.Launch_Client.Cap_Argument
              (Call, "Caps.Create_Endpoint",
               Rose.System_Calls.Create_Endpoint_Capability);
            Rose.Command_Line.Launch_Client.Cap_Argument
              (Call, "Source", Source);
            Rose.Command_Line.Launch_Client.Invoke (Call);
            View := Rose.Command_Line.Launch_Client.Cap_Result (Call, 0);
         exception
            when Invocation_Error =>
               View := Rose.Capabilities.Null_Capability;
         end;
         Rose.System_Calls.Delete_Cap (Endpoint);
      end Launch;

   begin
      if Viewing_Cap = Rose.Capabilities.Null_Capability then
         Set_Error ("'" & Label & "': petal has no viewers");
         return null;
      elsif not Rose.Kind_Names.Is_Archive_Kind (Kind) then
         Set_Error ("'" & Label & "': "
                    & Rose.Kind_Names.Kind_Name (Kind)
                    & " is not a kind of directory");
         return null;
      elsif Rose.System_Calls.Own_Bank.Cap
        = Rose.Capabilities.Null_Capability
      then
         Set_Error ("cannot view '" & Label & "'");
         return null;
      end if;

      Source := Entry_File (Directory, Index, Writable => False);
      Launch;

      if View = Rose.Capabilities.Null_Capability then
         Set_Error
           ((if Viewer_Found then "cannot view '" & Label & "'"
             else "'" & Label & "': "
                  & Rose.Kind_Names.Kind_Name (Kind) & " has no viewer"));
         Drop;
         return null;
      end if;

      --  The view is its kind's interface, which descends from
      --  Archives.Archive, whose Kinded_Directory ancestor is the root of
      --  its tree (ADR 0074, section 1).

      declare
         Archive : Rose.Interfaces.Archives.Archive.Client.Archive_Client :=
           Rose.Interfaces.Archives.Archive.Client.From_Cap (View);
      begin
         Result := Open_Directory
           (Archive.Kinded_Directory_Cap, Read_Only_Mode);
      end;

      Rose.System_Calls.Delete_Cap (Source);
      Result.View_File := View;
      Result.View_Bank := Bank;
      return Result;
   exception
      when Invocation_Error =>
         Set_Error
           ((if Viewer_Found then "cannot view '" & Label & "'"
             else "'" & Label & "': "
                  & Rose.Kind_Names.Kind_Name (Kind) & " has no viewer"));
         Drop;
         return null;
   end Open_View;

   -------------------------------
   -- Package_Installed_Library --
   -------------------------------

   function Package_Installed_Library
     (Package_Name : String;
      Major        : String)
      return Rose.Capabilities.Capability
   is
   begin
      if Binding_Cap = Rose.Capabilities.Null_Capability
        or else Package_Name = ""
        or else Major = ""
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      if not Installed_Open then
         Rose.Interfaces.Packages.Installed.Client.Open
           (Installed, Binding_Cap);
         Installed_Open := True;
      end if;

      declare
         Library : Rose.Interfaces.Files.Directory.Directory_Object'Class :=
                     Installed.Library (Package_Name, Major);
      begin
         return Library.Directory_Cap;
      end;
   exception
      when Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Package_Installed_Library;

   ---------------------
   -- Package_Library --
   ---------------------

   function Package_Library
     (Package_Name : String;
      Major        : String := "")
      return Rose.Capabilities.Capability
   is
      function Read_Only_Child
        (Parent : Directory_Access;
         Name   : String)
         return Rose.Capabilities.Capability;
      --  The directory Name in Parent, through its Directory interface,
      --  or the null cap if Parent has no directory called Name.

      ---------------------
      -- Read_Only_Child --
      ---------------------

      function Read_Only_Child
        (Parent : Directory_Access;
         Name   : String)
         return Rose.Capabilities.Capability
      is
         Index : Natural;
      begin
         if Parent = null or else Name = "" then
            return Rose.Capabilities.Null_Capability;
         end if;

         Index := Entry_Index (Parent, Name);
         if Index = 0
           or else Entry_Kind (Parent, Index)
             /= Rose.Interfaces.Files.Directory.Directory
         then
            return Rose.Capabilities.Null_Capability;
         end if;

         --  The library is read-only all the way down (ADR 0050, section
         --  3), so the role's Directory view gives nothing away.

         return Entry_Grant (Parent, Index, Read_Only_View);
      exception
         when Invocation_Error =>
            return Rose.Capabilities.Null_Capability;
      end Read_Only_Child;

      Cap : Rose.Capabilities.Capability;

   begin
      if Found_Count = Max_Found_Files then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  A package's major that the system's layer has gets the major's
      --  directory, from the packages server (#2078). Otherwise, a
      --  package with nothing in the library gets the null directory,
      --  never the null cap (ADR 0060, section 1).

      Cap := Package_Installed_Library (Package_Name, Major);
      if Cap = Rose.Capabilities.Null_Capability then
         Cap := Path_Grant
           (Find_Directory (Library_Name),
            Rose.Packages.Names.Package_Path (Package_Name));
      end if;
      if Cap = Rose.Capabilities.Null_Capability then
         Cap := Read_Only_Child
           (Find_Directory (System_Name), Null_Directory_Name);
      end if;

      if Cap /= Rose.Capabilities.Null_Capability then
         Found_Count := Found_Count + 1;
         Found_Files (Found_Count) := Cap;
      end if;
      return Cap;
   end Package_Library;

   -------------------
   -- Package_Major --
   -------------------

   function Package_Major
     (Package_Name : String;
      Version      : String)
      return String
   is
   begin
      if Binding_Cap = Rose.Capabilities.Null_Capability
        or else Package_Name = ""
        or else not Rose.Packages.Versions.Is_Version (Version)
      then
         return "";
      end if;

      declare
         Major : constant String :=
                   Rose.Packages.Versions.Major_Of (Version);
         Cap   : constant Rose.Capabilities.Capability :=
                   Package_Installed_Library (Package_Name, Major);
      begin
         if Cap = Rose.Capabilities.Null_Capability then
            return "";
         end if;
         Rose.System_Calls.Delete_Cap (Cap);
         return Major;
      end;
   end Package_Major;

   -------------------
   -- Package_State --
   -------------------

   function Package_State
     (Package_Name : String;
      Major        : String := "")
      return Rose.Capabilities.Capability
   is
      Home      : constant Directory_Access := Find_Directory (Home_Name);
      Directory : constant String :=
                    (if Major = ""
                     then Rose.Packages.Names.Package_Path (Package_Name)
                     else Rose.Packages.Names.Major_Path
                       (Package_Name, Major));

      function Make_Path
        (Parent : in out Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class;
         Path   : String)
         return Rose.Capabilities.Capability;
      --  The Writable_Directory of the directory at Path below Parent,
      --  making each directory on the way that isn't there. A directory
      --  that is made comes as its Full_Directory (#2397), which petal
      --  deletes and asks for its Writable_Directory, so that a command's
      --  role is the same whichever launch made it.

      ---------------
      -- Make_Path --
      ---------------

      function Make_Path
        (Parent : in out Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class;
         Path   : String)
         return Rose.Capabilities.Capability
      is
         Slash : Natural := 0;
      begin
         for I in Path'Range loop
            if Path (I) = '/' then
               Slash := I;
               exit;
            end if;
         end loop;

         declare
            Name : constant String :=
              (if Slash = 0 then Path else Path (Path'First .. Slash - 1));
            Rest : constant String :=
              (if Slash = 0 then "" else Path (Slash + 1 .. Path'Last));
         begin
            declare
               Made : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   Parent.Create_Directory (Name);
            begin
               Rose.System_Calls.Delete_Cap (Made.Writable_Directory_Cap);
            end;

            declare
               Child : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   Parent.Get_Writable_Directory (Parent.Find_Entry (Name));
            begin
               if Rest'Length = 0 then
                  return Child.Writable_Directory_Cap;
               end if;
               declare
                  Result : constant Rose.Capabilities.Capability :=
                    Make_Path (Child, Rest);
               begin
                  Rose.System_Calls.Delete_Cap (Child.Writable_Directory_Cap);
                  return Result;
               end;
            end;
         end;
      end Make_Path;

   begin
      if Home = null or else Home.Mode /= Writable_Mode
        or else Package_Name'Length = 0
        or else Found_Count = Max_Found_Files
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  Create_Directory gives the directory that is there already, so
      --  the first launch makes package-state and the directories of the
      --  package's path, and later ones find them. Making a directory
      --  needs no commit.

      declare
         Cap : constant Rose.Capabilities.Capability :=
           Make_Path
             (Home.Writable_Client, Package_State_Name & "/" & Directory);
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Found_Count := Found_Count + 1;
            Found_Files (Found_Count) := Cap;
         end if;
         return Cap;
      end;
   exception
      when Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Package_State;

   ------------------------
   -- Packages_Installed --
   ------------------------

   function Packages_Installed return Rose.Capabilities.Capability is
   begin
      return Installed_Cap;
   end Packages_Installed;

   ----------------
   -- Parse_Path --
   ----------------

   procedure Parse_Path
     (Path  : String;
      Root  : out Natural;
      Names : out Name_Array;
      Count : out Natural;
      Valid : out Boolean)
   is
      First : Positive := Path'First;
   begin
      Root := Current_Root;
      Count := 0;
      Valid := False;

      if Path = "" then
         Set_Error ("no path");
         return;
      end if;

      --  A ":" before the first "/" is a scheme (ADR 0044, section 5).
      --  A word with a scheme in the table names something to read, and
      --  only Open_Reader takes it (ADR 0057, section 2).

      for Ch of Path loop
         exit when Ch = '/';
         if Ch = ':' then
            if Find_Scheme (Path) > 0 then
               Set_Error
                 ("'" & Path & "': names something to read, not a file");
            else
               Set_Error ("'" & Path & "': petal knows no scheme");
            end if;
            return;
         end if;
      end loop;

      if Path'Length >= 2
        and then Path (Path'First .. Path'First + 1) = "//"
      then

         --  //name: the named directory, which is the authority.

         declare
            Slash : Natural := Path'Last + 1;
         begin
            for I in Path'First + 2 .. Path'Last loop
               if Path (I) = '/' then
                  Slash := I;
                  exit;
               end if;
            end loop;

            Root := Find_Root (Path (Path'First + 2 .. Slash - 1));
            if Root = 0 then
               declare
                  Found : Petal.Name_Case.Suggestions;
               begin
                  Add_Root_Matches
                    (Path (Path'First + 2 .. Slash - 1), Found);
                  Set_Error
                    ("no directory named '" & Path (Path'First .. Slash - 1)
                     & "'" & Petal.Name_Case.Hint (Found));
               end;
               return;
            end if;
            First := Slash + 1;
         end;

      elsif Root = 0 then
         Set_Error ("there is no current directory");
         return;

      elsif Path (Path'First) = '/' then

         --  /path: the root of the current directory.

         First := Path'First + 1;

      else

         --  A relative path starts with the current directory's path.

         for Level in 1 .. Depth loop
            Names (Level) := (Levels (Level).Name, Levels (Level).Name_Last);
         end loop;
         Count := Depth;
      end if;

      --  The names, separated by "/". A "/" at the end is allowed, but
      --  an empty name between two is not (ADR 0044, section 5).

      while First <= Path'Last loop
         declare
            Last : Natural := First - 1;
         begin
            while Last < Path'Last and then Path (Last + 1) /= '/' loop
               Last := Last + 1;
            end loop;

            declare
               Segment : constant String := Path (First .. Last);
               Base    : constant String := View_Base (Segment);
               Kind    : constant Rose.Objects.Endpoint_Id :=
                 (if Base = Segment then 0 else View_Kind (Segment));

               function Name return String
               is (if Base = Segment then Segment
                   else Base & ";" & Rose.Kind_Names.Kind_Name (Kind));
               --  A view's segment, with its kind as Rose.Kind_Names
               --  spells it, so that the same view has the same name on
               --  every path, and pwd writes it as it is read.
            begin
               if Base = "" then
                  Set_Error ("'" & Path & "': a name is missing");
                  return;
               elsif Base /= Segment and then Kind = 0 then

                  --  NAME;KIND views the file NAME as KIND (ADR 0074,
                  --  section 9): a segment's parameter, as RFC 3986,
                  --  section 3.3, allows.

                  Set_Error
                    ("'" & Path & "': petal knows no kind '"
                     & Segment (Segment'First + Base'Length + 1
                                .. Segment'Last)
                     & "'");
                  return;
               elsif Name = "." then
                  null;
               elsif Name = ".." then
                  if Count = 0 then
                     Set_Error ("'" & Path & "': //" & Root_Name (Root)
                                & " has no parent");
                     return;
                  end if;
                  Count := Count - 1;
               elsif Name'Length > Max_File_Name_Length then
                  Set_Error ("name too long: " & Name);
                  return;
               elsif Count = Max_Depth then
                  Set_Error ("'" & Path & "': too deep");
                  return;
               else
                  Count := Count + 1;
                  Names (Count).Name (1 .. Name'Length) := Name;
                  Names (Count).Last := Name'Length;
               end if;
            end;

            First := Last + 2;
         end;
      end loop;

      Valid := True;
   end Parse_Path;

   ----------------
   -- Path_Error --
   ----------------

   function Path_Error return String is (Error_Text (1 .. Error_Last));

   ----------------
   -- Path_Grant --
   ----------------

   function Path_Grant
     (Root : Directory_Access;
      Path : String)
      return Rose.Capabilities.Capability
   is
      Slash  : Natural := 0;
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            Slash := I;
            exit;
         end if;
      end loop;

      declare
         Leaf   : constant String :=
           (if Slash = 0 then Path else Path (Slash + 1 .. Path'Last));
         Parent : Directory_Access :=
           (if Slash = 0 then Root
            else Open_Path (Root, Path (Path'First .. Slash - 1)));
         Index  : Natural := 0;
         Result : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      begin
         if Parent /= null and then Leaf'Length > 0 then
            begin
               Index := Entry_Index (Parent, Leaf);
               if Index /= 0
                 and then Entry_Kind (Parent, Index)
                   = Rose.Interfaces.Files.Directory.Directory
               then

                  --  The library is read-only all the way down (ADR 0050,
                  --  section 3), and so is a state directory's view here.

                  Result := Entry_Grant (Parent, Index, Read_Only_View);
               end if;
            exception
               when Invocation_Error =>
                  Result := Rose.Capabilities.Null_Capability;
            end;
         end if;
         if Slash /= 0 then
            Close_Directory (Parent);
         end if;
         return Result;
      end;
   end Path_Grant;

   ----------------------------
   -- Previous_Package_State --
   ----------------------------

   function Previous_Package_State
     (Package_Name : String;
      Major        : String)
      return Rose.Capabilities.Capability
   is
      Home   : constant Directory_Access := Find_Directory (Home_Name);
      Best   : String (1 .. 64);
      Last   : Natural := 0;
      --  The major of the newest older state directory so far, which is
      --  shorter than a directory's name.
      Cap    : Rose.Capabilities.Capability :=
                 Rose.Capabilities.Null_Capability;

      procedure Consider (Name : String; Is_Directory : Boolean);
      --  Keep Name in Best, if Name is the state directory of a major of
      --  the package before Major, and after Best's.

      function Grant_Of
        (Parent : Directory_Access;
         Name   : String)
         return Rose.Capabilities.Capability;
      --  The read-only directory Name in Parent, or the null cap.

      --------------
      -- Consider --
      --------------

      procedure Consider (Name : String; Is_Directory : Boolean) is
      begin
         if Is_Directory
           and then Name'Length <= Best'Length
           and then Rose.Packages.Versions.Is_Major (Name)
           and then Rose.Packages.Versions.Major_Less (Name, Major)
           and then
             (Last = 0
              or else Rose.Packages.Versions.Major_Less
                (Best (1 .. Last), Name))
         then
            Last := Name'Length;
            Best (1 .. Last) := Name;
         end if;
      end Consider;

      --------------
      -- Grant_Of --
      --------------

      function Grant_Of
        (Parent : Directory_Access;
         Name   : String)
         return Rose.Capabilities.Capability
      is
         Index : Natural;
      begin
         if Parent = null then
            return Rose.Capabilities.Null_Capability;
         end if;
         Index := Entry_Index (Parent, Name);
         if Index = 0
           or else Entry_Kind (Parent, Index)
             /= Rose.Interfaces.Files.Directory.Directory
         then
            return Rose.Capabilities.Null_Capability;
         end if;
         return Entry_Grant (Parent, Index, Read_Only_View);
      exception
         when Invocation_Error =>
            return Rose.Capabilities.Null_Capability;
      end Grant_Of;

   begin
      if Found_Count = Max_Found_Files then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  A base command has no major, and so no older one. A package's
      --  command looks in home/package-state/<package> for its package's
      --  older majors, which petal never makes for it: only a major's own
      --  run makes its directory, so one that is there is one that the
      --  user has. The package's own directories, below its path, aren't
      --  majors, and are passed over.

      if Home /= null
        and then Rose.Packages.Versions.Is_Major (Major)
      then
         declare
            States : Directory_Access :=
              Open_Path
                (Home,
                 Package_State_Name & "/"
                 & Rose.Packages.Names.Package_Path (Package_Name));
         begin
            if States /= null then
               List_Entries (States, Consider'Access);
               if Last > 0 then
                  Cap := Grant_Of (States, Best (1 .. Last));
               end if;
               Close_Directory (States);
            end if;
         exception
            when Invocation_Error =>
               Close_Directory (States);
         end;
      end if;

      --  Otherwise the null directory, never the null cap, as for
      --  Package_Library (ADR 0060, section 1).

      if Cap = Rose.Capabilities.Null_Capability then
         Cap := Grant_Of (Find_Directory (System_Name), Null_Directory_Name);
      end if;

      if Cap /= Rose.Capabilities.Null_Capability then
         Found_Count := Found_Count + 1;
         Found_Files (Found_Count) := Cap;
      end if;
      return Cap;
   end Previous_Package_State;

   -------------------
   -- Publish_Entry --
   -------------------

   procedure Publish_Entry (Root : Positive) is
   begin
      if Names_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  The server keeps a copy of petal's read-only grant, which the
      --  directory's client keeps too (Grant_Of).

      declare
         Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client
           := Rose.Interfaces.Files.Directory.Client.From_Cap
                (Grant_Of (Directories (Root).Directory, Read_Only_View));
      begin
         Names_Admin.Set_Directory (Root_Name (Root), Directory);
      end;
   exception
      when Invocation_Error =>
         Ada_Text_IO.Put_Line
           ("petal: the names server refused " & Root_Name (Root));
   end Publish_Entry;

   --------------------
   -- Read_List_Type --
   --------------------

   procedure Read_List_Type
     (Path   : String;
      Id     : out Interfaces.Unsigned_64;
      Result : out List_Lookup)
   is
      use Ada.Streams;
      use type Interfaces.Unsigned_64;

      File_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Valid    : Boolean;
      Header   : Stream_Element_Array (1 .. 16);
      Count    : Stream_Element_Offset := 0;

      function Word (Index : Stream_Element_Offset)
                     return Interfaces.Unsigned_64;
      --  The little-endian word at Header (Index .. Index + 3).

      procedure Look (Directory : Directory_Access; Entry_Name : String);
      --  Find the ordinary file Entry_Name in Directory, and keep its File
      --  cap in File_Cap.

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Entry_Name : String) is
         Index : constant Natural :=
           (if Entry_Name = "" then 0
            else Entry_Index (Directory, Entry_Name));
      begin
         if Index /= 0
           and then Entry_Kind (Directory, Index)
             = Rose.Interfaces.Files.Directory.Ordinary_File
         then
            File_Cap := Entry_File (Directory, Index, Writable => False);
         end if;
      exception
         when Invocation_Error =>
            File_Cap := Rose.Capabilities.Null_Capability;
      end Look;

      ----------
      -- Word --
      ----------

      function Word (Index : Stream_Element_Offset)
                     return Interfaces.Unsigned_64
      is
         Result : Interfaces.Unsigned_64 := 0;
      begin
         for Offset in reverse Stream_Element_Offset range 0 .. 3 loop
            Result := Result * 256
              + Interfaces.Unsigned_64 (Header (Index + Offset));
         end loop;
         return Result;
      end Word;

   begin
      Id := 0;
      Result := Not_Readable;

      In_Directory (Path, Look'Access, Valid);
      if not Valid or else File_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         File : Rose.Interfaces.Files.File.Client.File_Client;
      begin
         Rose.Interfaces.Files.File.Client.Open (File, File_Cap);
         declare
            Reader : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
            Last   : Stream_Element_Offset;
         begin
            Rose.Interfaces.Files.File.Client.Close (File);

            --  A read can give less than was asked for: read until the
            --  header is whole, or the file ends.

            while Count < Header'Last loop
               Reader.Read (Header (Count + 1 .. Header'Last), Last);
               exit when Last <= Count;
               Count := Last;
            end loop;

            Reader_Clients.Close
              (Reader_Clients.Releasable_Reader_Client (Reader));
         end;
      end;

      --  "RLS2", the format word of Rose.Lists.Format.

      if Count < Header'Last or else Word (1) /= 16#3253_4C52# then
         Result := Not_A_List;
         return;
      end if;

      Id := Word (5) + Word (9) * 2 ** 32;
      Result := List_Found;
   exception
      when Invocation_Error =>
         Id := 0;
         Result := Not_Readable;
   end Read_List_Type;

   ---------------------
   -- Read_Only_Child --
   ---------------------

   --  A directory in an archive, and media's root, give Kinded_Directory
   --  as their Directory interface (ADR 0074, section 3; ADR 0078).

   function Read_Only_Child
     (Directory : Directory_Access;
      Index     : Positive)
      return Directory_Access
   is
      function Opened
        (Child : in out Rose.Interfaces.Files.Directory
           .Directory_Object'Class)
         return Directory_Access
      is (if Child.Directory_Cap = Rose.Capabilities.Null_Capability
          then null
          else Open_Directory (Child.Directory_Cap, Read_Only_Mode));

   begin
      case Directory.Mode is
         when Writable_Mode =>
            declare
               Child : Rose.Interfaces.Files.Directory
                 .Directory_Object'Class :=
                   Directory.Writable_Client.Get_Directory (Index);
            begin
               return Opened (Child);
            end;
         when Fixed_Mode =>
            declare
               Child : Rose.Interfaces.Files.Directory
                 .Directory_Object'Class :=
                   Directory.Fixed_Client.Get_Directory (Index);
            begin
               return Opened (Child);
            end;
         when Read_Only_Mode =>
            declare
               Child : Rose.Interfaces.Files.Directory
                 .Directory_Object'Class :=
                   Directory.Read_Only_Client.Get_Directory (Index);
            begin
               return Opened (Child);
            end;
      end case;
   end Read_Only_Child;

   -------------------
   -- Recorded_Kind --
   -------------------

   function Recorded_Kind
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id
   is
      No_Cap : constant Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kinded : Read_Only_Clients.Kinded_Directory_Client;
      Opened : Boolean := False;
      Cap    : Rose.Capabilities.Capability;
      Kind   : Rose.Objects.Endpoint_Id;
   begin
      if Directory.Mode = Read_Only_Mode then
         return Directory.Read_Only_Client.Entry_Kind (Index);
      end if;

      --  A directory gives Kinded_Directory as its Directory interface,
      --  whose cap the client keeps. Petal binds the cap of Entry_Kind
      --  alone, which closing the client deletes.

      Cap := Rose.System_Calls.Bound_Cap
        (Grant_Of (Directory, Read_Only_View),
         Rose.Interfaces.Files.Kinded_Directory.Entry_Kind_Endpoint);
      if Cap = No_Cap then
         return 0;
      end if;

      Read_Only_Clients.Open_Cap_Set
        (Kinded,
         Entry_Count        => No_Cap,
         Entry_Name         => No_Cap,
         Entry_Kind_Of      => No_Cap,
         Find_Entry         => No_Cap,
         Get_Branch         => No_Cap,
         Get_Leaf           => No_Cap,
         Created            => No_Cap,
         Modified           => No_Cap,
         Entry_File_Kind    => No_Cap,
         Entry_Size         => No_Cap,
         Entry_Created      => No_Cap,
         Entry_Modified     => No_Cap,
         Get_Ordinary_File  => No_Cap,
         Get_Directory      => No_Cap,
         Get_Special_Reader => No_Cap,
         Entry_Kind         => Cap);
      Opened := True;
      Kind := Kinded.Entry_Kind (Index);
      Read_Only_Clients.Close (Kinded);
      return Kind;
   exception
      when Invocation_Error =>
         if Opened then
            Read_Only_Clients.Close (Kinded);
         end if;
         return 0;
   end Recorded_Kind;

   ---------------------
   -- Redirect_Output --
   ---------------------

   procedure Redirect_Output
     (Path    : String;
      Append  : Boolean;
      Records : Boolean;
      Output  : out Rose.Capabilities.Capability;
      Result  : out Version_Lookup)
   is
      procedure Open (Directory : Directory_Access; Name : String);

      ----------
      -- Open --
      ----------

      procedure Open (Directory : Directory_Access; Name : String) is
         Index    : Natural;
         Answered : Boolean;
      begin
         Find_Index (Directory, Name, Index, Answered);
         if not Answered then
            Result := Bad_Path;
            return;
         end if;

         --  A redirection to a special file writes to its Stream, and
         --  never replaces it (ADR 0035, section 5).

         if Index /= 0
           and then Entry_Kind (Directory, Index)
             = Rose.Interfaces.Files.Directory.Special_File
         then
            declare
               Special : constant Rose.Capabilities.Capability :=
                 Special_File_Cap (Directory, Index);
            begin
               if Special = Rose.Capabilities.Null_Capability then
                  Result := No_Version;
                  return;
               end if;
               Rose.Interfaces.Streams.Stream.Client.Open
                 (Output_Stream, Special);
            end;
            Special_Output := True;
            Output := Output_Stream.Get_Write_Cap;
            Result := Version_Made;
            return;
         end if;

         --  A file's kind is fixed when its name is created (ADR 0047,
         --  section 1), so text can't replace a record file's records.
         --  Records added to a record file go after its own, if they are
         --  of its record, which the records command checks (#1755).
         --  Records added to an ordinary file that isn't empty would
         --  follow text, or make a second list, and are refused.

         if Index /= 0 and then Is_Record_File (Directory, Index) then
            if not Records then
               Result := Record_File;
               return;
            end if;
         elsif Index /= 0 and then Records and then Append
           and then Entry_Kind (Directory, Index)
             = Rose.Interfaces.Files.Directory.Ordinary_File
           and then (case Directory.Mode is
                        when Writable_Mode  =>
                           Directory.Writable_Client.Entry_Size (Index),
                        when Fixed_Mode     =>
                           Directory.Fixed_Client.Entry_Size (Index),
                        when Read_Only_Mode =>
                           Directory.Read_Only_Client.Entry_Size (Index))
                     /= 0
         then
            Result := Appending_Records;
            return;
         end if;

         Make_Version (Directory, Name, Output_File, Result, Records);
      exception
         when Invocation_Error =>
            Result := No_Version;
      end Open;

      Valid : Boolean;
   begin
      Output := Rose.Capabilities.Null_Capability;
      Result := No_Version;

      if Redirected or else Path'Length > Max_Path_Length then
         return;
      end if;

      In_Directory (Path, Open'Access, Valid);
      if not Valid then
         Result := Bad_Path;
         return;
      elsif Result /= Version_Made then
         return;
      end if;

      Output_Last := Path'Length;
      Output_Name (1 .. Output_Last) := Path;
      Redirected := True;

      if Special_Output then
         return;
      end if;

      declare
         function New_Writer
           return Rose.Interfaces.Streams.Releasable_Writer
             .Releasable_Writer_Object'Class;
         --  Rewrite, which empties the version, or Append.

         ----------------
         -- New_Writer --
         ----------------

         function New_Writer
           return Rose.Interfaces.Streams.Releasable_Writer
             .Releasable_Writer_Object'Class
         is
         begin
            if Append then
               return Output_File.Append;
            else
               return Output_File.Rewrite;
            end if;
         end New_Writer;

      begin
         declare
            Writer : Rose.Interfaces.Streams.Releasable_Writer
              .Releasable_Writer_Object'Class := New_Writer;
         begin
            Writer_Clients.Open (Output_Writer, Writer.Releasable_Writer_Cap);
         end;
      exception
         when Invocation_Error =>
            Close_Version (Output_File);
            Redirected := False;
            Result := No_Version;
            return;
      end;

      Output := Output_Writer.Get_Write_Cap;
   end Redirect_Output;

   ------------------------
   -- Redirection_Writer --
   ------------------------

   function Redirection_Writer return Rose.Capabilities.Capability is
   begin
      if not Redirected then
         return Rose.Capabilities.Null_Capability;
      elsif Special_Output then
         return Output_Stream.Writer_Cap;
      else
         return Output_Writer.Writer_Cap;
      end if;
   exception
      when Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Redirection_Writer;

   -------------------
   -- Release_Files --
   -------------------

   procedure Release_Files is
   begin
      for Cap of Found_Files (1 .. Found_Count) loop
         Rose.System_Calls.Delete_Cap (Cap);
      end loop;
      Found_Count := 0;

      --  Closing a reader releases it.

      for Reader of Readers (1 .. Reader_Count) loop
         begin
            Reader_Clients.Close (Reader);
         exception
            when Invocation_Error =>
               null;
         end;
      end loop;
      Reader_Count := 0;

      --  Closing a special file's client deletes petal's caps for it,
      --  and leaves the stream as it is.

      for Special of Special_Streams (1 .. Special_Count) loop
         Rose.Interfaces.Streams.Stream.Client.Close (Special);
      end loop;
      Special_Count := 0;

      --  The views that the command's paths went through end now.

      Release_Views (View_Floor);
   end Release_Files;

   ----------------------
   -- Release_Versions --
   ----------------------

   --  Releasing a version drops what wasn't committed, and ends the
   --  readers and writers opened from it.

   procedure Release_Versions is
   begin
      for Version of Versions (1 .. Version_Count) loop
         Close_Version (Version);
      end loop;
      Version_Count := 0;

      --  Closing a target releases it, which drops a PUT that wasn't
      --  committed (ADR 0057, section 7).

      for Target of Targets (1 .. Target_Count) loop
         begin
            Target_Clients.Close (Target);
         exception
            when Invocation_Error =>
               null;
         end;
      end loop;
      Target_Count := 0;
   end Release_Versions;

   -------------------
   -- Release_Views --
   -------------------

   procedure Release_Views (Mark : Natural) is
   begin
      while Held_Count > Mark loop
         Close_Directory (Held_Views (Held_Count));
         Held_Count := Held_Count - 1;
      end loop;
   end Release_Views;

   --------------
   -- Run_File --
   --------------

   procedure Run_File (Name : String; Found : out Boolean) is
      use Ada.Streams;
      File_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Valid  : Boolean;
      Buffer : Stream_Element_Array (1 .. 512);
      Last   : Stream_Element_Offset;
      Line   : String (1 .. 2000);
      Length : Natural := 0;
      Long   : Boolean := False;
      --  True while skipping the rest of a line that is too long.
      Mark        : constant Natural := Held_Count;
      Saved_Floor : constant Natural := View_Floor;
      --  The views held before, and the floor to put back.

      procedure End_Line;
      --  Run the line read so far, and start a new one.

      procedure Look (Directory : Directory_Access; Entry_Name : String);
      --  Find the ordinary file Entry_Name in Directory, and keep its File
      --  cap in File_Cap.

      --------------
      -- End_Line --
      --------------

      procedure End_Line is
      begin
         if Length > 0 and then Line (Length) = Character'Val (13) then
            Length := Length - 1;
         end if;

         if Long then
            Ada_Text_IO.Put_Line
              ("petal: " & Name & ": line too long");
         elsif Length > 0 then
            Petal.Read.Execute (Line (1 .. Length));
         end if;
         Length := 0;
         Long := False;
      end End_Line;

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Entry_Name : String) is
         Index : constant Natural :=
           (if Entry_Name = "" then 0
            else Entry_Index (Directory, Entry_Name));
      begin
         if Index /= 0
           and then Entry_Kind (Directory, Index)
             = Rose.Interfaces.Files.Directory.Ordinary_File
         then
            File_Cap := Entry_File (Directory, Index, Writable => False);
         end if;
      exception
         when Invocation_Error =>
            File_Cap := Rose.Capabilities.Null_Capability;
      end Look;

   begin

      --  Name is a path, from the current directory. If it doesn't lead
      --  to an ordinary file, nothing runs. The lines are run once the
      --  directories opened to find the file are closed.

      --  A file in a view needs the view while it is read, and the lines
      --  that it runs release only the views above the floor.

      Found := False;
      In_Directory (Name, Look'Access, Valid);
      Found := Valid and then File_Cap /= Rose.Capabilities.Null_Capability;
      if not Found then
         Release_Views (Mark);
         return;
      end if;
      View_Floor := Held_Count;

      --  A reader of its own, from the start of the file (ADR 0009). The
      --  file's client is closed once the reader is open, and closing
      --  the reader releases it.

      declare
         File : Rose.Interfaces.Files.File.Client.File_Client;
      begin
         Rose.Interfaces.Files.File.Client.Open (File, File_Cap);
         declare
            Reader : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
         begin
            Rose.Interfaces.Files.File.Client.Close (File);

            loop
               Reader.Read (Buffer, Last);
               exit when Last < Buffer'First;

               for Element of Buffer (Buffer'First .. Last) loop
                  if Element = 10 then
                     End_Line;
                  elsif Length = Line'Length then
                     Long := True;
                  else
                     Length := Length + 1;
                     Line (Length) := Character'Val (Element);
                  end if;
               end loop;
            end loop;

            --  A last line need not end with a line feed.

            End_Line;

            Reader_Clients.Close
              (Reader_Clients.Releasable_Reader_Client (Reader));
         end;
      end;

      View_Floor := Saved_Floor;
      Release_Views (Mark);
   exception
      when Invocation_Error =>
         Ada_Text_IO.Put_Line
           ("petal: cannot read " & Name);
         View_Floor := Saved_Floor;
         Release_Views (Mark);
   end Run_File;

   ----------------------
   -- Run_Startup_File --
   ----------------------

   procedure Run_Startup_File (Name : String) is
      Found : Boolean;
   begin

      --  The startup file is optional (#1327): a user with no .petalrc
      --  has nothing to run.

      Run_File (Name, Found);
   end Run_Startup_File;

   ---------------
   -- Set_Error --
   ---------------

   procedure Set_Error (Message : String) is
   begin
      Error_Last := Natural'Min (Message'Length, Error_Text'Length);
      Error_Text (1 .. Error_Last) :=
        Message (Message'First .. Message'First + Error_Last - 1);
   end Set_Error;

   ---------------
   -- Set_Layer --
   ---------------

   procedure Set_Layer (Layer : Rose.Capabilities.Capability) is
   begin
      if Layer /= Rose.Capabilities.Null_Capability then
         Layer_View_Cap :=
           Rose.System_Calls.Ancestor_Cap
             (Layer,
              Rose.Interfaces.Packages.Maintenance.Installed_Interface);
      end if;
   end Set_Layer;

   ----------------------
   -- Set_Names_Server --
   ----------------------

   procedure Set_Names_Server
     (Admin : Rose.Capabilities.Capability;
      Names : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Files.Directory_Names_Admin.Client.Open
        (Names_Admin, Admin);
      Names_Cap := Names;
      for Root in 1 .. Directory_Count loop
         Publish_Entry (Root);
      end loop;
   end Set_Names_Server;

   ------------------
   -- Set_Packages --
   ------------------

   procedure Set_Packages (Installed : Rose.Capabilities.Capability) is
   begin
      Installed_Cap := Installed;
   end Set_Packages;

   ----------------
   -- Set_System --
   ----------------

   procedure Set_System (Directory : Rose.Capabilities.Capability) is
   begin
      if Directory = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         System_Directory : constant Directory_Access :=
           Open_Directory (Directory, Fixed_Mode);
         Count            : constant Natural := Directory_Count;
         Index            : Natural;
      begin
         Add_Entry (System_Name, System_Directory);

         --  Looked up only once system is named, so that a failure here
         --  loses only the library. A full table has closed system.

         if Directory_Count = Count then
            return;
         end if;

         Index := Entry_Index (System_Directory, Library_Name);
         if Index /= 0
           and then Entry_Kind (System_Directory, Index)
             = Rose.Interfaces.Files.Directory.Directory
         then
            declare
               Library : constant Directory_Access :=
                 Child_Directory (System_Directory, Index);
            begin
               if Library /= null then
                  Add_Entry (Library_Name, Library);
               end if;
            end;
         end if;

         --  The USB sticks, read-only, if the system has them (ADR 0078,
         --  section 2).

         begin
            Index := Entry_Index (System_Directory, Media_Name);
            if Index /= 0
              and then Entry_Kind (System_Directory, Index)
                = Rose.Interfaces.Files.Directory.Directory
            then
               declare
                  Media : constant Directory_Access :=
                    Child_Directory (System_Directory, Index);
               begin
                  if Media /= null then
                     Add_Entry (Media_Name, Media);
                  end if;
               end;
            end if;
         exception
            when Invocation_Error =>
               Ada_Text_IO.Put_Line ("petal: no media directory");
         end;
      end;
   exception
      when Invocation_Error =>
         Ada_Text_IO.Put_Line ("petal: no library directory");
   end Set_System;

   -----------------
   -- Set_Viewing --
   -----------------

   procedure Set_Viewing (Table : Rose.Capabilities.Capability) is
   begin
      Viewing_Cap := Table;
   end Set_Viewing;

   ----------------------
   -- Special_File_Cap --
   ----------------------

   function Special_File_Cap
     (Directory : Directory_Access;
      Index     : Positive)
      return Rose.Capabilities.Capability
   is
   begin
      case Directory.Mode is
         when Writable_Mode =>
            declare
               Item : Rose.Interfaces.Streams.Stream
                 .Stream_Object'Class :=
                   Directory.Writable_Client.Get_Special_File (Index);
            begin
               return Item.Stream_Cap;
            end;
         when Fixed_Mode =>
            declare
               Item : Rose.Interfaces.Streams.Stream
                 .Stream_Object'Class :=
                   Directory.Fixed_Client.Get_Special_File (Index);
            begin
               return Item.Stream_Cap;
            end;
         when Read_Only_Mode =>

            --  An archive's tree has no special files (ADR 0074, section
            --  3).

            return Rose.Capabilities.Null_Capability;
      end case;
   end Special_File_Cap;

   -----------
   -- Start --
   -----------

   procedure Start (User : in out Rose.Interfaces.Users.User
     .User_Object'Class) is
   begin
      Session_User := User.User_Cap;

      declare
         Home : Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class := User.Home_Directory;
      begin
         if Home.Writable_Directory_Cap /= Rose.Capabilities.Null_Capability
         then
            Add_Directory (Home_Name, Home.Writable_Directory_Cap);
            Current_Root := Directory_Count;
         end if;
      end;
   exception
      when Invocation_Error =>
         Ada_Text_IO.Put_Line ("petal: no home directory");
   end Start;

   --------------
   -- User_Cap --
   --------------

   function User_Cap return Rose.Capabilities.Capability is
   begin
      return Session_User;
   end User_Cap;

   ---------------
   -- View_Base --
   ---------------

   function View_Base (Name : String) return String is
   begin
      for I in Name'Range loop
         if Name (I) = ';' then
            return Name (Name'First .. I - 1);
         end if;
      end loop;
      return Name;
   end View_Base;

   ---------------
   -- View_Hint --
   ---------------

   function View_Hint
     (Directory : Directory_Access;
      Index     : Positive;
      Name      : String)
      return String
   is
      Found : Rose.Objects.Endpoint_Id := 0;

      procedure Try (Kind : Rose.Objects.Endpoint_Id);
      --  Keep Kind if none is kept yet, it has a viewer, and the file holds
      --  its signature.

      ---------
      -- Try --
      ---------

      procedure Try (Kind : Rose.Objects.Endpoint_Id) is
      begin
         if Found = 0 and then Has_Viewer (Kind)
           and then Holds_Signature (Directory, Index, Kind)
         then
            Found := Kind;
         end if;
      end Try;

   begin
      Rose.Kind_Names.Iterate_Archive_Kinds (Try'Access);
      if Found = 0 then
         return "";
      end if;

      declare
         Kind_Name : constant String := Rose.Kind_Names.Kind_Name (Found);
      begin
         return "; its contents look like " & Kind_Name
           & ": use " & Name & ";" & Kind_Name
           & (if Directory.Mode = Writable_Mode then ", or retype it"
              else "");
      end;
   end View_Hint;

   ---------------
   -- View_Kind --
   ---------------

   function View_Kind (Name : String) return Rose.Objects.Endpoint_Id is
   begin
      for I in Name'Range loop
         if Name (I) = ';' then
            return Rose.Kind_Names.Kind_Of (Name (I + 1 .. Name'Last));
         end if;
      end loop;
      return 0;
   end View_Kind;

   -----------
   -- Views --
   -----------

   function Views return String is
      use Ada.Streams;
      File_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Valid    : Boolean;
      Buffer   : Stream_Element_Array (1 .. 512);
      Last     : Stream_Element_Offset;
      Too_Long : Boolean := False;

      procedure Look (Directory : Directory_Access; Entry_Name : String);
      --  Find the ordinary file Entry_Name in Directory, and keep its File
      --  cap in File_Cap.

      ----------
      -- Look --
      ----------

      procedure Look (Directory : Directory_Access; Entry_Name : String) is
         Index : constant Natural :=
           (if Entry_Name = "" then 0
            else Entry_Index (Directory, Entry_Name));
      begin
         if Index /= 0
           and then Entry_Kind (Directory, Index)
             = Rose.Interfaces.Files.Directory.Ordinary_File
         then
            File_Cap := Entry_File (Directory, Index, Writable => False);
         end if;
      exception
         when Invocation_Error =>
            File_Cap := Rose.Capabilities.Null_Capability;
      end Look;

   begin
      if Views_Read then
         return Views_Text (1 .. Views_Length);
      end if;

      Views_Read := True;
      In_Directory (Views_Path, Look'Access, Valid);
      if not Valid or else File_Cap = Rose.Capabilities.Null_Capability then
         return "";
      end if;

      declare
         File : Rose.Interfaces.Files.File.Client.File_Client;
      begin
         Rose.Interfaces.Files.File.Client.Open (File, File_Cap);
         declare
            Reader : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
         begin
            Rose.Interfaces.Files.File.Client.Close (File);

            loop
               Reader.Read (Buffer, Last);
               exit when Last < Buffer'First;

               for Element of Buffer (Buffer'First .. Last) loop
                  if Views_Length = Views_Text'Length then
                     Too_Long := True;
                  else
                     Views_Length := Views_Length + 1;
                     Views_Text (Views_Length) := Character'Val (Element);
                  end if;
               end loop;
            end loop;

            Reader_Clients.Close
              (Reader_Clients.Releasable_Reader_Client (Reader));
         end;
      end;

      --  A view cut short would give the wrong fields: keep only the
      --  whole lines.

      if Too_Long then
         Ada_Text_IO.Put_Line ("petal: " & Views_Path & " is too long");
         while Views_Length > 0
           and then Views_Text (Views_Length) /= Character'Val (10)
         loop
            Views_Length := Views_Length - 1;
         end loop;
      end if;

      return Views_Text (1 .. Views_Length);
   exception
      when Invocation_Error =>
         Ada_Text_IO.Put_Line ("petal: cannot read " & Views_Path);
         Views_Length := 0;
         return "";
   end Views;

   ----------
   -- Walk --
   ----------

   procedure Walk
     (Root   : Positive;
      Names  : Name_Array;
      Count  : Natural;
      Opened : in out Level_Array;
      Keep   : out Natural;
      Target : out Directory_Access;
      Valid  : out Boolean;
      Fresh  : Boolean := False)
   is
      function Name (Level : Positive) return String
      is (Names (Level).Name (1 .. Names (Level).Last));

   begin
      Keep := 0;
      Valid := False;

      if Root = Current_Root then
         while Keep < Depth and then Keep < Count
           and then Levels (Keep + 1).Name (1 .. Levels (Keep + 1).Name_Last)
                      = Name (Keep + 1)
         loop
            Keep := Keep + 1;
         end loop;
      end if;

      --  A kept directory that has gone takes the ones below it with it.

      if Fresh then
         for Level in 1 .. Keep loop
            if not Answers (Levels (Level).Directory) then
               Keep := Level - 1;
               exit;
            end if;
         end loop;
      end if;

      Target :=
        (if Keep > 0 then Levels (Keep).Directory
         else Directories (Root).Directory);

      for Level in Keep + 1 .. Count loop
         declare
            Index    : Natural := 0;
            Answered : Boolean;
            Child    : Directory_Access;
         begin
            begin
               Find_Index
                 (Target, View_Base (Name (Level)), Index, Answered);
               if not Answered then
                  null;
               elsif View_Kind (Name (Level)) /= 0 then

                  --  NAME;KIND: a view of the file NAME as KIND (ADR 0074,
                  --  section 9), whatever kind its directory records.

                  if Index = 0 then
                     Set_Error
                       ("no file named '" & View_Base (Name (Level)) & "'"
                        & Case_Hint (Target, View_Base (Name (Level))));
                  elsif Entry_Kind (Target, Index)
                    /= Rose.Interfaces.Files.Directory.Ordinary_File
                  then
                     Set_Error
                       ("'" & View_Base (Name (Level)) & "' is not a file");
                  else
                     Child := Open_View
                       (Target, Index, View_Base (Name (Level)),
                        View_Kind (Name (Level)));
                  end if;
               elsif Index = 0 then
                  Set_Error
                    ("no directory named '" & Name (Level) & "'"
                     & Case_Hint (Target, Name (Level)));
               elsif Entry_Kind (Target, Index)
                 = Rose.Interfaces.Files.Directory.Ordinary_File
                 and then Is_Archive (Target, Index)
               then

                  --  An archive is a directory as well as a file, and
                  --  its tree is read-only (ADR 0074, section 1).

                  Child := Open_Directory
                    (Archive_Tree_Cap (Target, Index), Read_Only_Mode);
               elsif Entry_Kind (Target, Index)
                 = Rose.Interfaces.Files.Directory.Ordinary_File
               then
                  Set_Error ("'" & Name (Level) & "' is not a directory"
                             & View_Hint (Target, Index, Name (Level)));
               elsif Entry_Kind (Target, Index)
                 /= Rose.Interfaces.Files.Directory.Directory
               then
                  Set_Error ("'" & Name (Level) & "' is not a directory");
               else
                  Child := Child_Directory (Target, Index);
                  if Child = null then
                     Set_Error ("cannot open '" & Name (Level) & "'");
                  end if;
               end if;
            exception
               when E : Invocation_Error =>
                  Set_Error
                    (With_Reason ("cannot open '" & Name (Level) & "'", E));
                  Child := null;
            end;

            if Child = null then
               for Item of Opened (Keep + 1 .. Level - 1) loop
                  Close_Level (Item);
               end loop;
               Target := null;
               return;
            end if;

            Opened (Level) :=
              (Names (Level).Name, Names (Level).Last, Child);
            Target := Child;
         end;
      end loop;

      Valid := True;
   end Walk;

   --------------------
   -- With_Directory --
   --------------------

   procedure With_Directory
     (Path    : String;
      Process : not null access procedure (Target : Directory_Access))
   is
      Root   : Natural;
      Names  : Name_Array;
      Count  : Natural := 0;
      Opened : Level_Array;
      Keep   : Natural := 0;
      Target : Directory_Access;
      Valid  : Boolean;
   begin
      if Path = "" then
         Target := Current_Directory;
         if Target /= null then
            Process (Target);
         end if;
         return;
      end if;

      Parse_Path (Path, Root, Names, Count, Valid);
      if Valid then
         Walk (Root, Names, Count, Opened, Keep, Target, Valid);
      end if;
      if not Valid then
         return;
      end if;

      begin
         Process (Target);
      exception
         when others =>
            for Item of Opened (Keep + 1 .. Count) loop
               Close_Level (Item);
            end loop;
            raise;
      end;

      for Item of Opened (Keep + 1 .. Count) loop
         Close_Level (Item);
      end loop;
   end With_Directory;

   -----------------
   -- With_Reason --
   -----------------

   function With_Reason
     (Message : String;
      Failure : Ada.Exceptions.Exception_Occurrence)
      return String
   is
      Text : constant String := Ada.Exceptions.Exception_Message (Failure);
   begin
      for I in Text'First .. Text'Last - 2 loop
         if Text (I .. I + 1) = ": " then
            return Message & Text (I .. Text'Last);
         end if;
      end loop;
      return Message;
   end With_Reason;

end Petal.Session;
