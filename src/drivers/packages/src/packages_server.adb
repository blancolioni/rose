with Ada.Characters.Handling;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with System.Storage_Elements;

with Rose.Crypto.SHA_256;
with Rose.Interface_Level;
with Rose.Objects;
with Rose.Packages.Index_Checks;
with Rose.Packages.Indexes;
with Rose.Packages.Manifests;
with Rose.Packages.Names;
with Rose.Packages.Signatures;
with Rose.Packages.Sources;
with Rose.Packages.Versions;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive.Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Linking_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Packages.Library_Admin.Server;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Packages.Maintenance.Server;
with Rose.Interfaces.Packages.User_Layers.Server;
with Rose.Interfaces.Processes.Exec.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Users.User;

with Packages_Build;

package body Packages_Server is

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Capability_Identifier;
   use type Rose.Words.Word_32;
   use type System.Storage_Elements.Storage_Array;
   use type System.Storage_Elements.Storage_Offset;

   package Maintenance renames Rose.Interfaces.Packages.Maintenance;
   package Maintenance_Server renames Maintenance.Server;
   package Index_Checks renames Rose.Packages.Index_Checks;
   package Indexes renames Rose.Packages.Indexes;
   package Manifests renames Rose.Packages.Manifests;
   package Signatures renames Rose.Packages.Signatures;
   package Sources renames Rose.Packages.Sources;
   package Versions renames Rose.Packages.Versions;

   package Directories renames Rose.Interfaces.Files.Directory;
   use type Directories.File_Kind;
   package Directory_Clients renames Rose.Interfaces.Files.Directory.Client;
   package Linking renames Rose.Interfaces.Files.Linking_Directory;
   package Linking_Clients renames Linking.Client;
   package Admin_Server renames Rose.Interfaces.Packages.Library_Admin.Server;
   package File_Clients renames Rose.Interfaces.Files.File.Client;
   package Launches renames Rose.Interfaces.Processes.Launch;
   package Readers renames Rose.Interfaces.Streams.Releasable_Reader;
   package Reader_Clients renames Readers.Client;
   package Writers renames Rose.Interfaces.Streams.Releasable_Writer;
   package Writer_Clients renames Writers.Client;
   package Restorables renames Rose.Interfaces.Processes.Restorable.Server;
   package Layers_Server renames Rose.Interfaces.Packages.User_Layers.Server;
   package Kinded_Clients renames
     Rose.Interfaces.Files.Kinded_Writable_Directory.Client;

   Format : constant Rose.Words.Word_32 := 6;
   --  The version of this server's part of the state:
   --
   --    the system's Packages.Maintenance object's identifier
   --    the Restorable object's identifier
   --    the system's table and its pending install, as a layer's are
   --    written below
   --    the number of the library's folders that it can link into, and
   --    each one's path and whether the server made it
   --    the number of index records, and each one's source, series,
   --    target and record (#2390)
   --    the User_Layers object's identifier (#2083)
   --    the number of users' layers, and each one's number, its user's
   --    name, its Packages.Maintenance object's identifier, whether it
   --    has made its archives directory, and its table and pending
   --    install
   --
   --  A layer's table is the number of its packages, and each package:
   --  its name, major and version, the id of the key that signed it,
   --  whether it has a library tree, the number of its commands and each
   --  command's name, the number of packages that it needs and each
   --  one's name, major and lowest version, whether it is held, and the
   --  name of its previous archive, or "" (#2086). Its pending install is
   --  whether one is, and if it is, the package's name and major, the
   --  name of its archive, the number of exec names that it has used, and
   --  each one, its version, and the number of exec names of the version
   --  that it replaces, and each one.
   --
   --  Each package's caps are named, with the layer's prefix, "" for the
   --  system and "u<number>." for a user's: its library tree,
   --  "<n>.library", if it has one, and its commands' launch caps,
   --  "<n>.command.<m>". The archive is found by its name in the layer's
   --  archives directory, so no cap to it is kept. A user's layer's caps
   --  are its user's home, "u<number>.home", the user's packages bank,
   --  "u<number>.bank", and its archives directory, "u<number>.archives",
   --  once it has made it. Each folder's Linking_Directory is
   --  "folder.<n>". Format 5 had no lowest versions, holds, previous
   --  archives, or pending versions and replaced names, and its needs
   --  read with no lowest version. Format 4 had no users' layers,
   --  format 3 had no index
   --  records, format 2 had no folders, and format 1 had the first
   --  identifier and a count of 0, and reads as an empty table.
   --  Cap_Set_Service, Exec, Commands, Archives and Library are the
   --  command's arguments, which Rose.Replacement hands over (#901).

   Packages_Folder : constant String := "packages";
   --  The directory in a user's home that holds the archives of the
   --  user's own packages (ADR 0077, section 3).

   Installing_Name : constant String := "installing.zip";
   --  The name of the copy of an archive while it is checked, before it
   --  is given its own name.

   Most_Text_Bytes : constant := 1_048_576;
   --  The longest manifest that Install reads.

   Most_Signature_Bytes : constant := 256;
   --  More than a signature has: one longer than this is refused.

   Exec_Name_Length : constant := 64;
   --  The longest name that exec gives a program (#2075).

   Sources_Path : constant String := "rose/core/florist/settings/sources";
   --  The system's package sources, below the library: the settings of
   --  florist's package that the build installs (ADR 0077, section 7;
   --  #2389), which are what the packages server trusts an index by.

   Context  : aliased Rose.Server.Server_Context;
   Commands : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   --  The base system's registry, which a lookup asks first.

   Exec     : Rose.Interfaces.Processes.Exec.Client.Exec_Client;
   Library_Root : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  Exec, to install and retire programs, and the library's
   --  Linking_Directory, below which each of the system's packages'
   --  library trees is linked.

   Last_Found   : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The Launch that the last Find returned from the registry. The reply
   --  took a copy, and the next Find deletes this one, so that the server
   --  keeps one registry command's cap at most, and not one for each
   --  lookup. A package's command's Launch is the table's own.

   Taken_Over    : Boolean := False;
   System_Id     : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id : Rose.Objects.Capability_Identifier := 0;
   Layers_Id     : Rose.Objects.Capability_Identifier := 0;
   --  Set by Read_State: the identifiers of the system's object, which
   --  holders' caps name, of the Restorable object, which the kernel
   --  calls after a restore, and of the User_Layers object, or 0 if the
   --  old version had none.

   Buffer : Ada.Streams.Stream_Element_Array (1 .. 4096);
   --  For copying and reading the bytes of files.

   --  The table of the system's packages (ADR 0077, section 2).

   package String_Vectors is
     new Ada.Containers.Vectors (Positive, Unbounded_String);

   package String_Sorting is new String_Vectors.Generic_Sorting;

   type Command_Record is
      record
         Name   : Unbounded_String;
         Launch : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
      end record;

   package Command_Vectors is
     new Ada.Containers.Vectors (Positive, Command_Record);

   type Need_Record is
      record
         Name    : Unbounded_String;
         Major   : Unbounded_String;
         Version : Unbounded_String;
      end record;
   --  A package that a package needs: its name and major, and the lowest
   --  version that it needs, or "" if the table came from a version of
   --  the server that didn't keep it (#2086).

   package Need_Vectors is
     new Ada.Containers.Vectors (Positive, Need_Record);

   type Package_Record is
      record
         Name     : Unbounded_String;
         Major    : Unbounded_String;
         Version  : Unbounded_String;
         Key_Id   : Rose.Crypto.SHA_256.Digest := (others => 0);
         Library  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
         Commands : Command_Vectors.Vector;
         Needs    : Need_Vectors.Vector;
         Held     : Boolean := False;
         Previous : Unbounded_String;
      end record;
   --  A package that the table has: Library is the Directory of its
   --  archive's library tree, or null if it has none, and each command's
   --  Launch is exec's for its program. These are the only caps that the
   --  server keeps for a package: its archive, a file of the zip kind in
   --  system/packages, is found by its name. Held is whether Update
   --  refuses it (ADR 0077, section 9; #2086). Previous is the name of the
   --  archive of the version that the last Update replaced, or "": a
   --  process may still read that version's library tree, which deleting
   --  the archive would end, so it is kept until the next Update or
   --  Remove of the major (section 6).

   package Package_Vectors is
     new Ada.Containers.Vectors (Positive, Package_Record);

   type Pending_Record is
      record
         Active  : Boolean := False;
         Name    : Unbounded_String;
         Major   : Unbounded_String;
         Archive  : Unbounded_String;
         Names    : String_Vectors.Vector;
         Version  : Unbounded_String;
         Replaced : String_Vectors.Vector;
      end record;
   --  The install that has begun to change things, if Active: the
   --  package's name and major, the name of its archive in the layer's
   --  archives directory, the names it has given exec, its version, and,
   --  for an Update, the exec names of the version that it replaces,
   --  which are retired once the table has the new one. It is cleared
   --  once the package is in the table and, for the system, its library
   --  is linked, and undone if the install fails or the system is
   --  restored before the package reached the table (ADR 0077, section
   --  5).

   --  The library's folders (ADR 0077, section 9; #2397).

   type Folder_Record is
      record
         Path : Unbounded_String;
         Link : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
         Made : Boolean := False;
      end record;

   package Folder_Vectors is
     new Ada.Containers.Vectors (Positive, Folder_Record);

   Folders : Folder_Vectors.Vector;
   --  The folders of the library that the server can link into, below
   --  the library itself: each one's path, such as "language/leander",
   --  its Linking_Directory, and whether the server made it. A package's
   --  major is linked into the folder of its package, which the server
   --  makes, with any group folders above it, when it first needs it: a
   --  directory gives a folder's Full_Directory only to whoever made it,
   --  and the server keeps it narrowed to its Linking_Directory. Init
   --  gives the folders that it made through Library_Admin. A folder that
   --  the server made goes again once it is empty.

   --  The records of the system's sources' indexes (ADR 0077, section 7;
   --  #2390).

   type Index_Record is
      record
         Source : Unbounded_String;
         Series : Unbounded_String;
         Target : Unbounded_String;
         Text   : Unbounded_String;
      end record;

   package Index_Record_Vectors is
     new Ada.Containers.Vectors (Positive, Index_Record);

   Index_Records : Index_Record_Vectors.Vector;
   --  For each of the system's sources, series and target whose index
   --  has been checked, the record of the newest (Index_Checks): its
   --  sequence number and the SHA-256 of its text. Every user's florist
   --  checks against the same record, so no one is handed an index older
   --  than one that anyone on the system has read.

   --  The layers (ADR 0077, sections 2 and 3): the system's, and each
   --  user's (#2083).

   type Layer_Object is
     limited new Maintenance_Server.Maintenance_Interface with
      record
         Number   : Natural := 0;
         User     : Unbounded_String;
         Home     : Kinded_Clients.Kinded_Writable_Directory_Client;
         Bank     : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
         Archives : Kinded_Clients.Kinded_Writable_Directory_Client;
         Made     : Boolean := False;
         Table    : Package_Vectors.Vector;
         Pending  : Pending_Record;
         Id       : Rose.Objects.Capability_Identifier := 0;
      end record;
   --  A layer of packages. Number is 0 for the system's, and a user's
   --  own number, from 1, for a user's, whose name is User. Home is the
   --  user's home, as its Kinded_Writable_Directory, and Bank the user's
   --  packages bank, from which exec reserves the pages of the user's
   --  programs (#2076): neither is open for the system. Id is the
   --  identifier that a user's layer had in the state that this version
   --  took over, which holders' caps name. Archives is the
   --  directory of the layer's archives, files of the zip kind:
   --  system/packages, or for a user home/packages, which the server
   --  makes the first time that it installs a package for the user, as
   --  only a directory's maker is given it as a Kinded_Writable_Directory;
   --  Made is True once it has. Table has the layer's packages, in the
   --  order in which they were installed, and Pending its install.

   type Layer_Access is access all Layer_Object;

   function Is_System (Layer : Layer_Object'Class) return Boolean
   is (Layer.Number = 0);

   overriding function Lookup_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of
         (Context, Item, Maintenance.Lookup_Interface));

   overriding function Installed_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of
         (Context, Item, Maintenance.Installed_Interface));

   overriding function Maintenance_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of (Context, Item));

   overriding function Find
     (Item : in out Layer_Object;
      Name : String)
      return Launches.Launch_Object'Class;

   overriding function First_Position
     (Item : in out Layer_Object;
      From : String)
      return Natural;

   overriding function Name_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String;

   overriding function Installed_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String;

   overriding function Library
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Directories.Directory_Object'Class;

   overriding function Need_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String;

   overriding procedure Check_Index
     (Item      : in out Layer_Object;
      Index     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Signature : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Install
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Remove
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String);

   overriding function Archive_Deleted
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Boolean;

   overriding procedure Update
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Hold
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String);

   overriding procedure Unhold
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String);

   overriding function Is_Held
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Boolean;

   overriding function Offer
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
      return Maintenance.Offer_Result;

   The_System : aliased Layer_Object;

   package Layer_Vectors is
     new Ada.Containers.Vectors (Positive, Layer_Access);

   Users : Layer_Vectors.Vector;
   --  The users' layers, in the order in which they were made: each one's
   --  Number is its position. A layer stays as long as the server does.

   --  The users' layers' maker (#2083).

   type Layers_Object is
     limited new Layers_Server.User_Layers_Interface with null record;

   overriding function User_Layers_Cap
     (Item : in out Layers_Object)
      return Rose.Capabilities.Capability
   is (Layers_Server.Cap_Of (Context, Item));

   overriding function For_User
     (Item : in out Layers_Object;
      User : in out Rose.Interfaces.Users.User.User_Object'Class)
      return Maintenance.Maintenance_Object'Class;

   The_Layers : aliased Layers_Object;

   --  The kernel's call after a restore.

   type Restorable_Object is
     limited new Restorables.Restorable_Interface with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Restorables.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Restorable_Object);

   The_Restorable : aliased Restorable_Object;

   --  Init's handover of the library's folders that it made (#2397).

   type Admin_Object is
     limited new Admin_Server.Library_Admin_Interface with null record;

   overriding function Library_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability
   is (Admin_Server.Cap_Of (Context, Item));

   overriding procedure Add_Directory
     (Item      : in out Admin_Object;
      Path      : String;
      Directory : in out Linking.Linking_Directory_Object'Class);

   The_Admin : aliased Admin_Object;

   type Seen_Array is array (Positive range <>) of Boolean;
   --  For each entry of a manifest, whether the archive has it.

   procedure Abandon (Layer : in out Layer_Object);
   --  Undo Layer's pending install: retire the names it gave exec, delete
   --  its archive, remove the folders that it made and left empty, and
   --  clear it. Nothing that fails here is reported, since it may not
   --  have got that far.

   function Archive_Name (Name, Major, Version : String) return String;
   --  The name of a package's archive in a layer's archives directory:
   --  "<name>-<major>-<version>.zip", with the name as
   --  Rose.Packages.Names.Dashed_Name gives it.

   procedure Check_Tree
     (Directory : in out Directory_Clients.Directory_Client;
      Path      : String;
      Manifest  : Manifests.Manifest;
      Seen      : in out Seen_Array);
   --  Check each file in Directory, whose path in the archive is Path,
   --  and in each directory below it: every one but the manifest and the
   --  signature must be an entry of Manifest, once, with its hash. Mark
   --  each in Seen. Raise Constraint_Error if one isn't.

   procedure Copy_Bytes
     (Archive : in out File_Clients.File_Client;
      Target  : in out Rose.Interfaces.Files.Writable_File.Client
        .Writable_File_Client);
   --  Write the bytes of Archive to Target.

   procedure Delete_Archive (Layer : in out Layer_Object; Name : String);
   --  Delete the file Name in Layer's archives directory, if there is one.

   procedure Ensure_Archives (Layer : in out Layer_Object);
   --  Make a user's layer's archives directory, home/packages, if it
   --  hasn't one, or the user has deleted it since. It fails if the home
   --  has a packages entry that the server didn't make, since only a
   --  directory's maker is given it as a Kinded_Writable_Directory, which
   --  archives need.

   function Ensure_Folder (Path : String) return Rose.Capabilities.Capability;
   --  The Linking_Directory of the library's folder Path, made now, with
   --  any folders above it that the library hasn't, if the server has
   --  none: the library's own for "". It fails if the library has an
   --  entry of that name that the server can't link into.

   function Exec_Name
     (Layer                         : Layer_Object;
      Name, Major, Version, Command : String)
      return String;
   --  The name that exec has the program of Command, of the package Name
   --  at Version, in Major, in Layer, by:
   --  "<layer>:<name>-<major>:<version>:<command>" (ADR 0077, section 2),
   --  with "s" for the system's layer and "u<number>" for a user's.

   procedure Find_In_Table
     (Layer         : Layer_Object;
      Name          : String;
      Package_Index : out Natural;
      Command_Index : out Natural);
   --  The package and the command that Name finds in Layer's table, or 0
   --  for both. A qualified name, "<package>.<command>" in lower case,
   --  names its package, and a command's own name names the first package
   --  installed that has it. Of that package, Name finds the newest major
   --  that has the command, or with "@<major>" after it, as in
   --  "leander@1", that major (ADR 0077, section 9; #2084). A command's
   --  own name with a major finds nothing if an earlier layer has the
   --  name, as the name alone would find the earlier layer's command.

   function Find_Folder (Path : String) return Natural;
   --  The index of the folder Path in Folders, or 0.

   function Folder_Cap (Path : String) return Rose.Capabilities.Capability;
   --  The Linking_Directory of the library's folder Path that the server
   --  has, or null: the library's own for "".

   function Find_Package
     (Layer       : Layer_Object;
      Name, Major : String)
      return Natural;
   --  The index in Layer's table of the package Name in Major, or 0.

   procedure Forget_Operations (File : in out File_Clients.File_Client);
   --  Delete the caps for File's operations, which its client made, but
   --  not File's own cap: for a client of a cap that the server's handler
   --  deletes itself, as it does an argument's when the call fails.

   function File_Text
     (File : in out File_Clients.File_Client;
      Name : String)
      return String;
   --  The text of File, which Name names in a failure's message: at most
   --  Most_Text_Bytes.

   function Hash_Of
     (File : in out File_Clients.File_Client)
      return Rose.Crypto.SHA_256.Digest;
   --  The SHA-256 of the bytes of File.

   function Image (Value : Natural) return String;
   --  Value in decimal, without a space.

   type Archive_Mode is (Installing, Updating, Offering);

   function Install_Archive
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class;
      Mode    : Archive_Mode)
      return Maintenance.Offer_Result;
   --  Install's work, Update's, and Offer's: verify Archive and put its
   --  package in Item's table, in place of the version of its major that
   --  the table has when Updating (ADR 0077, sections 5 and 6). When
   --  Offering, it replaces a version only with a newer one, adds a major
   --  only to a package that the table has, and otherwise changes nothing
   --  and says why (#2088). It returns New_Major for an install, Updated
   --  for an update, and Offer's result when Offering.

   procedure Install_Commands
     (Layer     : in out Layer_Object;
      Root      : in out Directory_Clients.Directory_Client;
      Manifest  : Manifests.Manifest;
      Installed : in out Package_Record);
   --  Install each command of Manifest in exec, from bin/<command> in
   --  Root, under its exec name, which is first added to Layer's pending
   --  install, and add it to Installed with its Launch. A user's
   --  programs are reserved from the user's packages bank.

   function Layer_Of (Number : Natural) return Layer_Access;
   --  The layer whose Number is Number: the system's for 0.

   function Leaf_Of (Path : String) return String;
   --  The last name of Path: "leander" for "language/leander".

   procedure Link_Library (Index : Positive);
   --  Link the library tree of the system's package Index, if it has one,
   --  into the folder of its package, as its major, read-only: such as
   --  language/leander/1 (ADR 0077, section 9). A failure isn't
   --  reported: the package is in the table, and Library still gives its
   --  tree. A user's packages are never linked: their libraries are found
   --  through their user's layer (section 3).

   procedure Open_Folder
     (Folder : out Linking_Clients.Linking_Directory_Client;
      Link   : Rose.Capabilities.Capability);
   --  Open Folder on the operations that the server uses of the folder
   --  whose Linking_Directory is Link. Closing it deletes the caps of
   --  those operations, and not Link, which the server keeps.

   procedure Open_Library (Root : out Directory_Clients.Directory_Client);
   --  Root, a client of the library's directory operations, each bound
   --  from Library_Root: closing it deletes them, and not Library_Root.

   function Parent_Of (Path : String) return String;
   --  Path without its last name: "language" for "language/leander", and
   --  "" for "language".

   procedure Prune_Folders (Path : String);
   --  Remove the folder Path, if the server made it and it is empty, and
   --  then each folder above it in the same way.

   procedure Read_Bytes
     (File   : in out File_Clients.File_Client;
      Result : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset);
   --  Read File into Result, which is filled from its start; Last is the
   --  index of the last byte. Raise Constraint_Error if File doesn't fit.

   function Read_Text
     (Root : in out Directory_Clients.Directory_Client;
      Name : String)
      return String;
   --  The bytes of the file Name in Root, as a string. Raise
   --  Constraint_Error if it isn't an ordinary file or is too long.

   function Record_Of (Source, Series, Target : String) return Natural;
   --  The position of the record of the source, series and target in
   --  Index_Records, or 0 if there is none.

   procedure Read_Table
     (Stream  : not null access Ada.Streams.Root_Stream_Type'Class;
      Named   : Rose.Replacement.Named_Caps;
      Layer   : in out Layer_Object;
      Prefix  : String;
      Version : Rose.Words.Word_32);
   --  Read Layer's table and pending install, as Write_Table wrote them
   --  in the state's format Version.

   function Registry_Has (Name : String) return Boolean;
   --  The base system's registry has a command called Name.

   procedure Resolve
     (Layer         : Layer_Object;
      Name          : String;
      Owner         : out Natural;
      Package_Index : out Natural;
      Command_Index : out Natural);
   --  The command that Name finds in the packages that Layer sees, after
   --  the registry: Package_Index is 0 if it finds none, and otherwise the
   --  package's index in the table of the layer whose Number is Owner. The
   --  system's packages are looked in first, and then, for a user's
   --  layer, the user's own, so that no user's package hides a system's
   --  command, except that the user's copy of the same package and major,
   --  signed by the same key, is found in place of the system's (ADR
   --  0077, section 2).

   procedure Restore_Pending (Layer : in out Layer_Object);
   --  After a restore, undo Layer's pending install if the package never
   --  reached its table, or finish it if it did.

   function Running_Series return String;
   --  The running series, as a manifest or an index gives it: "0.6".

   procedure Retire (Name : String);
   --  Retire exec's program Name, if exec has one.

   function Same_Name
     (Left  : Unbounded_String;
      Right : String)
      return Boolean;
   --  Left and Right name the same package: a package's name is an IDL
   --  name, in which case doesn't count, so Editor.Kilo is editor.KILO
   --  (ADR 0077, section 9; #2341).

   function Same_Text
     (Left  : Unbounded_String;
      Right : String)
      return Boolean;
   --  Left is Right.

   function Source_Keys
     (Source : String)
      return Signatures.Trusted_Key_Array;
   --  The keys of Source, if it is one of the system's sources: listed in
   --  the order of the settings below Sources_Path, with each key that
   --  is well formed in its keys. An empty array if it isn't one, or has
   --  no key.

   function Table_Names (Layer : Layer_Object) return String_Vectors.Vector;
   --  The names that the commands of the packages that Layer sees are
   --  found by, in alphabetical order, each once: every command's
   --  qualified name, and each command's own name that the registry
   --  doesn't have, and each of these with "@<major>" for a major that
   --  Resolve finds only so (#2084).

   procedure Write_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps;
      Layer  : Layer_Object;
      Prefix : String);
   --  Write Layer's table and pending install, naming its packages' caps
   --  with Prefix before them.

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Layer : in out Layer_Object) is
      Pending : Pending_Record renames Layer.Pending;
   begin
      if not Pending.Active then
         return;
      end if;

      for Name of Pending.Names loop
         Retire (To_String (Name));
      end loop;

      if Length (Pending.Archive) > 0 then
         Delete_Archive (Layer, To_String (Pending.Archive));
      end if;

      if Is_System (Layer) and then Length (Pending.Name) > 0 then
         Prune_Folders
           (Rose.Packages.Names.Package_Path (To_String (Pending.Name)));
      end if;

      Pending := (others => <>);
   end Abandon;

   -------------------
   -- Add_Directory --
   -------------------

   overriding procedure Add_Directory
     (Item      : in out Admin_Object;
      Path      : String;
      Directory : in out Linking.Linking_Directory_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      if Path'Length = 0 then
         raise Constraint_Error with "packages: a folder needs a path";
      elsif Find_Folder (Path) /= 0 then
         raise Constraint_Error with "packages: " & Path & " is given already";
      end if;

      Folders.Append
        (Folder_Record'(Path => To_Unbounded_String (Path),
                        Link => Directory.Linking_Directory_Cap,
                        Made => False));
   end Add_Directory;

   ---------------------
   -- Archive_Deleted --
   ---------------------

   overriding function Archive_Deleted
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Boolean
   is
      Index : constant Natural := Find_Package (Item, Name, Major);
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      end if;

      --  The system's archives are in system/packages, which no user can
      --  change. A user's are in home/packages, which the user can
      --  delete, or delete an archive from: a folder that the user made
      --  in its place isn't the one that holds them.

      if Is_System (Item) then
         return False;
      elsif not Item.Made
        or else Item.Home.Find_Entry (Packages_Folder) = 0
      then
         return True;
      end if;

      declare
         Found : Package_Record renames Item.Table (Index);
      begin
         return Item.Archives.Find_Entry
           (Archive_Name
              (To_String (Found.Name), To_String (Found.Major),
               To_String (Found.Version))) = 0;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Archive_Deleted;

   ------------------
   -- Archive_Name --
   ------------------

   function Archive_Name (Name, Major, Version : String) return String is
   begin
      return Rose.Packages.Names.Dashed_Name (Name, Major) & "-" & Version
        & ".zip";
   end Archive_Name;

   -----------------
   -- Check_Index --
   -----------------

   overriding procedure Check_Index
     (Item      : in out Layer_Object;
      Index     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Signature : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
      pragma Unreferenced (Item);
      Index_File     : File_Clients.File_Client;
      Signature_File : File_Clients.File_Client;
      Index_Open     : Boolean := False;
      Signature_Open : Boolean := False;

      procedure Close_All (Succeeded : Boolean);
      --  Close the clients of the two files. Their caps are the caller's
      --  arguments, which the handler deletes itself if the call fails,
      --  so then only the caps for their operations go.

      ---------------
      -- Close_All --
      ---------------

      procedure Close_All (Succeeded : Boolean) is
      begin
         if Index_Open then
            if Succeeded then
               Index_File.Close;
            else
               Forget_Operations (Index_File);
            end if;
            Index_Open := False;
         end if;
         if Signature_Open then
            if Succeeded then
               Signature_File.Close;
            else
               Forget_Operations (Signature_File);
            end if;
            Signature_Open := False;
         end if;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end Close_All;

   begin
      Index_File.Open (Index.File_Cap);
      Index_Open := True;
      Signature_File.Open (Signature.File_Cap);
      Signature_Open := True;

      declare
         Text  : constant String := File_Text (Index_File, "the index");
         Read  : constant Indexes.Index := Indexes.To_Index (Text);
         Bytes : System.Storage_Elements.Storage_Array
           (1 .. Most_Signature_Bytes);
         Last  : System.Storage_Elements.Storage_Offset;
      begin
         Read_Bytes (Signature_File, Bytes, Last);

         if not Indexes.Is_Valid (Read) then
            raise Constraint_Error
              with "packages: the index isn't valid: "
              & Indexes.Problem_Kind'Image (Indexes.Problem (Read))
              & " at line " & Image (Indexes.Problem_Line (Read));
         elsif Indexes.Series (Read) /= Running_Series then
            raise Constraint_Error
              with "packages: the index is for series "
              & Indexes.Series (Read) & ", not " & Running_Series;
         elsif Indexes.Target (Read) /= Packages_Build.Target then
            raise Constraint_Error
              with "packages: the index is for "
              & Indexes.Target (Read) & ", not " & Packages_Build.Target;
         end if;

         declare
            Source   : constant String := Indexes.Source (Read);
            Keys     : constant Signatures.Trusted_Key_Array :=
              Source_Keys (Source);
            Digest   : Rose.Crypto.SHA_256.Digest;
            Position : constant Natural :=
              Record_Of (Source, Running_Series, Packages_Build.Target);
            Recorded : constant String :=
              (if Position = 0 then ""
               else To_String (Index_Records (Position).Text));
            Sequence : constant String := Indexes.Sequence (Read);
         begin
            if Keys'Length = 0 then
               raise Constraint_Error
                 with "packages: " & Source
                 & " isn't one of the system's sources";
            end if;

            case Indexes.Check_Signature (Read, Bytes (1 .. Last), Keys) is
               when Signatures.Verified =>
                  null;
               when Signatures.Wrong_Length | Signatures.Untrusted_Key =>
                  raise Constraint_Error
                    with "packages: the index isn't signed by a key of "
                    & Source;
               when others =>
                  raise Constraint_Error
                    with "packages: the index's signature doesn't verify";
            end case;

            declare
               Bytes : System.Storage_Elements.Storage_Array
                 (1 .. Text'Length);
            begin
               for I in Text'Range loop
                  Bytes (System.Storage_Elements.Storage_Offset
                           (I - Text'First + 1)) :=
                    Character'Pos (Text (I));
               end loop;
               Digest := Rose.Crypto.SHA_256.Hash (Bytes);
            end;

            if Recorded /= ""
              and then not Index_Checks.Is_Record (Recorded)
            then
               raise Constraint_Error
                 with "packages: the record of " & Source & " is damaged";
            end if;

            case Index_Checks.Check_Sequence (Recorded, Sequence, Digest) is
               when Index_Checks.First_Index =>
                  Index_Records.Append
                    (Index_Record'
                       (Source => To_Unbounded_String (Source),
                        Series => To_Unbounded_String (Running_Series),
                        Target => To_Unbounded_String
                          (Packages_Build.Target),
                        Text   => To_Unbounded_String
                          (Index_Checks.Record_Text (Sequence, Digest))));
               when Index_Checks.Newer_Index =>
                  Index_Records (Position).Text :=
                    To_Unbounded_String
                      (Index_Checks.Record_Text (Sequence, Digest));
               when Index_Checks.Same_Index =>
                  null;
               when Index_Checks.Older_Index =>
                  raise Constraint_Error
                    with "packages: an older index of " & Source
                    & ": sequence " & Sequence & ", and "
                    & Index_Checks.Record_Sequence (Recorded)
                    & " has been read";
               when Index_Checks.Changed_Index =>
                  raise Constraint_Error
                    with "packages: " & Source & "'s index "
                    & Sequence & " has changed since it was read";
            end case;
         end;
      end;

      Close_All (True);
   exception
      when others =>
         Close_All (False);
         raise;
   end Check_Index;

   ----------------
   -- Check_Tree --
   ----------------

   procedure Check_Tree
     (Directory : in out Directory_Clients.Directory_Client;
      Path      : String;
      Manifest  : Manifests.Manifest;
      Seen      : in out Seen_Array)
   is
   begin
      for Index in 1 .. Directory.Entry_Count loop
         declare
            Name : constant String := Directory.Entry_Name (Index);
            Full : constant String :=
              (if Path = "" then Name else Path & "/" & Name);
         begin
            case Directory.Entry_File_Kind (Index) is
               when Directories.Directory =>
                  declare
                     Found : Directories.Directory_Object'Class :=
                       Directory.Get_Directory (Index);
                     Child : Directory_Clients.Directory_Client;
                  begin
                     Child.Open (Found.Directory_Cap);
                     begin
                        Check_Tree (Child, Full, Manifest, Seen);
                     exception
                        when others =>
                           Child.Close;
                           raise;
                     end;
                     Child.Close;
                  end;

               when Directories.Ordinary_File =>
                  if Full /= "manifest" and then Full /= "signature" then
                     declare
                        Entry_Index : constant Natural :=
                          Manifests.Find_Entry (Manifest, Full);
                        File        : File_Clients.File_Client;
                        Hash        : Rose.Crypto.SHA_256.Digest;
                     begin
                        if Entry_Index = 0 then
                           raise Constraint_Error
                             with "packages: " & Full
                             & " isn't in the manifest";
                        elsif Seen (Entry_Index) then
                           raise Constraint_Error
                             with "packages: " & Full & " is there twice";
                        end if;

                        declare
                           Found : Rose.Interfaces.Files.File
                             .File_Object'Class :=
                               Directory.Get_Ordinary_File (Index);
                        begin
                           File.Open (Found.File_Cap);
                        end;
                        begin
                           Hash := Hash_Of (File);
                        exception
                           when others =>
                              File.Close;
                              raise;
                        end;
                        File.Close;

                        if Hash /= Manifests.Entry_Hash (Manifest, Entry_Index)
                        then
                           raise Constraint_Error
                             with "packages: " & Full
                             & " isn't what the manifest says";
                        end if;
                        Seen (Entry_Index) := True;
                     end;
                  end if;

               when Directories.Special_File =>
                  raise Constraint_Error
                    with "packages: " & Full & " is a special file";
            end case;
         end;
      end loop;
   end Check_Tree;

   ----------------
   -- Copy_Bytes --
   ----------------

   procedure Copy_Bytes
     (Archive : in out File_Clients.File_Client;
      Target  : in out Rose.Interfaces.Files.Writable_File.Client
        .Writable_File_Client)
   is
      Source : Reader_Clients.Releasable_Reader_Client;
      Writer : Writer_Clients.Releasable_Writer_Client;
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      declare
         Opened : Readers.Releasable_Reader_Object'Class :=
           Archive.Open_Reader;
      begin
         Source.Open (Opened.Releasable_Reader_Cap);
      end;

      begin
         declare
            Started : Writers.Releasable_Writer_Object'Class :=
              Target.Rewrite;
         begin
            Writer.Open (Started.Releasable_Writer_Cap);
         end;
      exception
         when others =>
            Source.Close;
            raise;
      end;

      begin
         loop
            Source.Read (Buffer, Last);
            exit when Last < Buffer'First;
            Writer.Write (Buffer (Buffer'First .. Last));
         end loop;
      exception
         when others =>
            Writer.Close;
            Source.Close;
            raise;
      end;
      Writer.Close;
      Source.Close;
   end Copy_Bytes;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Exec            : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Archives        : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      System          : out Rose.Capabilities.Capability;
      Library_Admin   : out Rose.Capabilities.Capability;
      User_Layers     : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Packages_Server.Commands.Open (Commands);
      Packages_Server.Exec.Open (Exec);
      The_System.Archives.Open (Archives);
      The_System.Made := True;
      Library_Root := Library;

      if Taken_Over then
         Maintenance_Server.Attach (Context, The_System'Access, System_Id);
      else
         Maintenance_Server.Attach (Context, The_System'Access);
      end if;

      --  Each user's layer that the state had, with its identifier, which
      --  its holders' caps name.

      for Layer of Users loop
         Maintenance_Server.Attach (Context, Layer, Layer.Id);
      end loop;

      if Restorable_Id /= 0 then
         Restorables.Attach (Context, The_Restorable'Access, Restorable_Id);
      else
         Restorables.Attach (Context, The_Restorable'Access);
      end if;

      Admin_Server.Attach (Context, The_Admin'Access);
      Layers_Server.Attach (Context, The_Layers'Access, Layers_Id);

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      System := The_System.Maintenance_Cap;
      Library_Admin := The_Admin.Library_Admin_Cap;
      User_Layers := The_Layers.User_Layers_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   --------------------
   -- Delete_Archive --
   --------------------

   procedure Delete_Archive (Layer : in out Layer_Object; Name : String) is
   begin
      if Layer.Made then
         Layer.Archives.Delete_File (Name);
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Delete_Archive;

   ---------------------
   -- Ensure_Archives --
   ---------------------

   procedure Ensure_Archives (Layer : in out Layer_Object) is
      Home : Kinded_Clients.Kinded_Writable_Directory_Client renames
               Layer.Home;
   begin
      if Is_System (Layer) then
         return;
      end if;

      if Layer.Made then
         if Home.Find_Entry (Packages_Folder) /= 0 then
            return;
         end if;

         --  The user has deleted home/packages, and with it the archives
         --  of the user's packages: a new one is made.

         Layer.Archives.Close;
         Layer.Made := False;
      end if;

      if Home.Find_Entry (Packages_Folder) /= 0 then
         raise Constraint_Error
           with "packages: home/" & Packages_Folder
           & " wasn't made by packages, so it can't hold packages: "
           & "move it away to install one";
      end if;

      declare
         Created : Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class :=
             Home.Create_Directory (Packages_Folder);
         Full    : constant Rose.Capabilities.Capability :=
           Created.Writable_Directory_Cap;
         Kinded  : constant Rose.Capabilities.Capability :=
           Rose.System_Calls.Ancestor_Cap
             (Full,
              Rose.Interfaces.Files.Kinded_Writable_Directory
                .Kinded_Writable_Directory_Interface);
      begin

         --  The directory's Full_Directory, which its maker is given, of
         --  which the server needs only the Kinded_Writable_Directory.

         Rose.System_Calls.Delete_Cap (Full);
         if Kinded = Rose.Capabilities.Null_Capability then
            raise Constraint_Error
              with "packages: home/" & Packages_Folder
              & " can't hold archives";
         end if;
         Layer.Archives.Open (Kinded);
         Layer.Made := True;
      end;
   end Ensure_Archives;

   -------------------
   -- Ensure_Folder --
   -------------------

   function Ensure_Folder (Path : String) return Rose.Capabilities.Capability
   is
      Have : constant Rose.Capabilities.Capability := Folder_Cap (Path);
   begin
      if Have /= Rose.Capabilities.Null_Capability then
         return Have;
      end if;

      declare
         Parent_Link : constant Rose.Capabilities.Capability :=
           Ensure_Folder (Parent_Of (Path));
         Leaf        : constant String := Leaf_Of (Path);
         Parent      : Linking_Clients.Linking_Directory_Client;
         Made        : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      begin
         Open_Folder (Parent, Parent_Link);
         begin
            if Parent.Find_Entry (Leaf) = 0 then
               declare
                  Created : Rose.Interfaces.Files.Writable_Directory
                    .Writable_Directory_Object'Class :=
                      Parent.Create_Directory (Leaf);
               begin
                  declare
                     Full : constant Rose.Capabilities.Capability :=
                       Created.Writable_Directory_Cap;
                  begin

                     --  The folder's Full_Directory, of which the server
                     --  needs only the Linking_Directory (#2397).

                     Made := Rose.System_Calls.Ancestor_Cap
                       (Full, Linking.Linking_Directory_Interface);
                     Rose.System_Calls.Delete_Cap (Full);
                  end;
               end;
            end if;
         exception
            when others =>
               Parent.Close;
               raise;
         end;
         Parent.Close;

         if Made = Rose.Capabilities.Null_Capability then
            raise Constraint_Error
              with "packages: the library has " & Path
              & " already, and packages can't link into it";
         end if;

         Folders.Append
           (Folder_Record'(Path => To_Unbounded_String (Path),
                           Link => Made,
                           Made => True));
         return Made;
      end;
   end Ensure_Folder;

   ---------------
   -- Exec_Name --
   ---------------

   function Exec_Name
     (Layer                         : Layer_Object;
      Name, Major, Version, Command : String)
      return String
   is
      Prefix : constant String :=
        (if Is_System (Layer) then "s" else "u" & Image (Layer.Number));
   begin
      return Prefix & ":" & Rose.Packages.Names.Dashed_Name (Name, Major)
        & ":" & Version & ":" & Command;
   end Exec_Name;

   ---------------
   -- File_Text --
   ---------------

   function File_Text
     (File : in out File_Clients.File_Client;
      Name : String)
      return String
   is
      Size : constant System.Storage_Elements.Storage_Count := File.Size;
   begin
      if Size > Most_Text_Bytes then
         raise Constraint_Error with "packages: " & Name & " is too long";
      end if;

      declare
         Bytes : System.Storage_Elements.Storage_Array (1 .. Size);
         Last  : System.Storage_Elements.Storage_Offset;
      begin
         Read_Bytes (File, Bytes, Last);
         return Result : String (1 .. Natural (Last)) do
            for I in Result'Range loop
               Result (I) := Character'Val
                 (Bytes (System.Storage_Elements.Storage_Offset (I)));
            end loop;
         end return;
      end;
   end File_Text;

   ----------
   -- Find --
   ----------

   overriding function Find
     (Item : in out Layer_Object;
      Name : String)
      return Launches.Launch_Object'Class
   is
      Owner         : Natural;
      Package_Index : Natural;
      Command_Index : Natural;
   begin
      if Last_Found /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Last_Found);
         Last_Found := Rose.Capabilities.Null_Capability;
      end if;

      --  The base system's registry first, so that no package hides one
      --  of its commands. The registry gives the null cap for a name that
      --  it doesn't have.

      begin
         declare
            Found : Launches.Launch_Object'Class := Commands.Find (Name);
         begin
            Last_Found := Found.Launch_Cap;
         end;
         if Last_Found /= Rose.Capabilities.Null_Capability then
            return Launches.Client.From_Cap (Last_Found);
         end if;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      --  Then the packages. A name that none has gives the null cap, as
      --  the registry's Find does.

      Resolve (Item, Name, Owner, Package_Index, Command_Index);
      if Package_Index = 0 then
         return Launches.Client.From_Cap (Rose.Capabilities.Null_Capability);
      end if;

      return Launches.Client.From_Cap
        (Layer_Of (Owner).Table (Package_Index).Commands (Command_Index)
           .Launch);
   end Find;

   -----------------
   -- Find_Folder --
   -----------------

   function Find_Folder (Path : String) return Natural is
   begin
      for Index in 1 .. Folders.Last_Index loop
         if To_String (Folders (Index).Path) = Path then
            return Index;
         end if;
      end loop;
      return 0;
   end Find_Folder;

   -------------------
   -- Find_In_Table --
   -------------------

   procedure Find_In_Table
     (Layer         : Layer_Object;
      Name          : String;
      Package_Index : out Natural;
      Command_Index : out Natural)
   is
      Table   : Package_Vectors.Vector renames Layer.Table;
      At_Sign : Natural := 0;

      function Earlier_Has (Own : String) return Boolean;
      --  An earlier layer than Layer finds a command by its own name Own:
      --  the registry, or for a user's layer, the system's packages.

      -----------------
      -- Earlier_Has --
      -----------------

      function Earlier_Has (Own : String) return Boolean is
      begin
         if Registry_Has (Own) then
            return True;
         elsif Is_System (Layer) then
            return False;
         end if;

         declare
            P, C : Natural;
         begin
            Find_In_Table (The_System, Own, P, C);
            return P /= 0;
         end;
      end Earlier_Has;

   begin
      Package_Index := 0;
      Command_Index := 0;

      for I in reverse Name'Range loop
         if Name (I) = '@' then
            At_Sign := I;
            exit;
         end if;
      end loop;

      declare
         Base   : constant String :=
           (if At_Sign = 0 then Name
            else Name (Name'First .. At_Sign - 1));
         Wanted : constant String :=
           (if At_Sign = 0 then "" else Name (At_Sign + 1 .. Name'Last));
         Owner  : Unbounded_String;
         Short  : Unbounded_String;
      begin
         if At_Sign /= 0 and then not Versions.Is_Major (Wanted) then
            return;
         end if;

         --  The package that the name names: a qualified name's, or the
         --  first installed that has the command. Qualified names have
         --  a dot, and a command's own name has none, so a name is one
         --  or the other.

         Find_Owner :
         for Item of Table loop
            for Command of Item.Commands loop
               declare
                  Own  : constant String := To_String (Command.Name);
                  Full : constant String :=
                    Ada.Characters.Handling.To_Lower (To_String (Item.Name))
                    & "." & Own;
               begin
                  if Full = Base
                    or else (Own = Base
                             and then (At_Sign = 0
                                       or else not Earlier_Has (Own)))
                  then
                     Owner := Item.Name;
                     Short := Command.Name;
                     exit Find_Owner;
                  end if;
               end;
            end loop;
         end loop Find_Owner;

         if Owner = Null_Unbounded_String then
            return;
         end if;

         --  Its major: the one named, or the newest that has the command.

         for P in 1 .. Table.Last_Index loop
            if Table (P).Name = Owner
              and then
                (if Wanted /= ""
                 then Same_Text (Table (P).Major, Wanted)
                 else Package_Index = 0
                   or else Versions.Major_Less
                     (To_String (Table (Package_Index).Major),
                      To_String (Table (P).Major)))
            then
               for C in 1 .. Table (P).Commands.Last_Index loop
                  if Table (P).Commands (C).Name = Short then
                     Package_Index := P;
                     Command_Index := C;
                  end if;
               end loop;
            end if;
         end loop;
      end;
   end Find_In_Table;

   ------------------
   -- Find_Package --
   ------------------

   function Find_Package
     (Layer       : Layer_Object;
      Name, Major : String)
      return Natural
   is
   begin
      for P in 1 .. Layer.Table.Last_Index loop
         if Same_Name (Layer.Table (P).Name, Name)
           and then Same_Text (Layer.Table (P).Major, Major)
         then
            return P;
         end if;
      end loop;
      return 0;
   end Find_Package;

   --------------------
   -- First_Position --
   --------------------

   --  The registry's names and the table's are listed together, in
   --  alphabetical order: none is in both, since the table lists a
   --  command's own name only if the registry doesn't have it, and the
   --  registry has no qualified names.

   overriding function First_Position
     (Item : in out Layer_Object;
      From : String)
      return Natural
   is
      Before : Natural := 0;
   begin
      for Name of Table_Names (Item) loop
         if To_String (Name) < From then
            Before := Before + 1;
         end if;
      end loop;
      return Commands.First_Position (From) + Before;
   end First_Position;

   ----------------
   -- Folder_Cap --
   ----------------

   function Folder_Cap (Path : String) return Rose.Capabilities.Capability
   is
   begin
      if Path'Length = 0 then
         return Library_Root;
      end if;

      declare
         Index : constant Natural := Find_Folder (Path);
      begin
         if Index = 0 then
            return Rose.Capabilities.Null_Capability;
         end if;
         return Folders (Index).Link;
      end;
   end Folder_Cap;

   --------------
   -- For_User --
   --------------

   --  A user is known by name: the User_Layers cap is held only by those
   --  who start the users' sessions, and they hold each user's User.

   overriding function For_User
     (Item : in out Layers_Object;
      User : in out Rose.Interfaces.Users.User.User_Object'Class)
      return Maintenance.Maintenance_Object'Class
   is
      pragma Unreferenced (Item);
      Name : constant String := User.Name;
   begin
      if Name'Length = 0 then
         raise Constraint_Error with "packages: a user needs a name";
      end if;

      for Layer of Users loop
         if Same_Text (Layer.User, Name) then
            return Maintenance.Client.From_Cap (Layer.Maintenance_Cap);
         end if;
      end loop;

      --  The user's first: the layer holds the user's home and packages
      --  bank, and makes home/packages when it first installs.

      declare
         Layer : constant Layer_Access := new Layer_Object;
      begin
         declare
            Home : Rose.Interfaces.Files.Kinded_Writable_Directory
              .Kinded_Writable_Directory_Object'Class :=
                User.Home_Directory;
         begin
            Layer.Home.Open (Home.Kinded_Writable_Directory_Cap);
         end;
         declare
            Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
              User.Packages_Bank;
         begin
            Layer.Bank := Bank.Bank_Cap;
         end;

         Layer.Number := Users.Last_Index + 1;
         Layer.User := To_Unbounded_String (Name);
         Users.Append (Layer);
         Maintenance_Server.Attach (Context, Layer);
         return Maintenance.Client.From_Cap (Layer.Maintenance_Cap);
      end;
   end For_User;

   -----------------------
   -- Forget_Operations --
   -----------------------

   procedure Forget_Operations (File : in out File_Clients.File_Client) is
   begin
      for Cap of Rose.Capabilities.Capability_Array'
        (File.Get_Open_Reader_Cap, File.Get_Created_Cap,
         File.Get_Modified_Cap, File.Get_Size_Cap,
         File.Get_Open_Seekable_Reader_Cap)
      loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Forget_Operations;

   -------------
   -- Hash_Of --
   -------------

   function Hash_Of
     (File : in out File_Clients.File_Client)
      return Rose.Crypto.SHA_256.Digest
   is
      Reader  : Reader_Clients.Releasable_Reader_Client;
      State   : Rose.Crypto.SHA_256.Context;
      Last    : Ada.Streams.Stream_Element_Offset;
      Result  : Rose.Crypto.SHA_256.Digest;
   begin
      declare
         Opened : Readers.Releasable_Reader_Object'Class := File.Open_Reader;
      begin
         Reader.Open (Opened.Releasable_Reader_Cap);
      end;

      Rose.Crypto.SHA_256.Initialize (State);
      begin
         loop
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            declare
               Bytes : System.Storage_Elements.Storage_Array
                 (1 .. System.Storage_Elements.Storage_Offset (Last));
            begin
               for I in Bytes'Range loop
                  Bytes (I) := System.Storage_Elements.Storage_Element
                    (Buffer (Ada.Streams.Stream_Element_Offset (I)));
               end loop;
               Rose.Crypto.SHA_256.Update (State, Bytes);
            end;
         end loop;
      exception
         when others =>
            Reader.Close;
            raise;
      end;
      Reader.Close;
      Rose.Crypto.SHA_256.Finish (State, Result);
      return Result;
   end Hash_Of;

   ----------
   -- Hold --
   ----------

   overriding procedure Hold
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
   is
      Index : constant Natural := Find_Package (Item, Name, Major);
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      end if;
      Item.Table (Index).Held := True;
   end Hold;

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   -------------
   -- Install --
   -------------

   --  The steps of ADR 0077, section 5: copy the archive, check the copy,
   --  install its commands, add it to the layer's table, and, for the
   --  system, link its library. Pending records what has changed before
   --  the table has the package, and Abandon undoes it if a step fails.

   overriding procedure Install
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
      Ignored : constant Maintenance.Offer_Result :=
        Install_Archive (Item, Archive, Installing);
      pragma Unreferenced (Ignored);
   begin
      null;
   end Install;

   ---------------------
   -- Install_Archive --
   ---------------------

   function Install_Archive
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class;
      Mode    : Archive_Mode)
      return Maintenance.Offer_Result
   is
      Replacing   : Boolean := Mode = Updating;
      Offered     : Maintenance.Offer_Result :=
        (if Mode = Installing then Maintenance.New_Major
         else Maintenance.Updated);
      Left_Alone  : exception;
      --  An offer that changes nothing, which isn't a failure.
      Busy        : exception;
      --  Another install is pending, which this call mustn't undo.
      Pending     : Pending_Record renames Item.Pending;
      Table       : Package_Vectors.Vector renames Item.Table;
      Source      : File_Clients.File_Client;
      Copy        : Rose.Interfaces.Files.Writable_File.Client
        .Writable_File_Client;
      Root        : Directory_Clients.Directory_Client;
      Installed   : Package_Record;
      Committed   : Boolean := False;
      Source_Open : Boolean := False;
      Copy_Open   : Boolean := False;
      Root_Open   : Boolean := False;

      procedure Close_All (Succeeded : Boolean);
      --  Close the clients that the install opened. Source's cap is the
      --  caller's argument, which the handler deletes itself if the call
      --  fails, so then only the caps for its operations go.

      ---------------
      -- Close_All --
      ---------------

      procedure Close_All (Succeeded : Boolean) is
      begin
         if Root_Open then
            Root.Close;
            Root_Open := False;
         end if;
         if Copy_Open then
            Copy.Close;
            Copy_Open := False;
         end if;
         if Source_Open then
            if Succeeded then
               Source.Close;
            else
               Forget_Operations (Source);
            end if;
            Source_Open := False;
         end if;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end Close_All;

   begin
      if Pending.Active then
         raise Busy;
      end if;

      --  The copy, which is what is checked, so that the bytes can't
      --  change after they are. A file of that name is left over from an
      --  install that failed before it could delete it. A user's archives
      --  are kept in home/packages, which is made now if it is new.

      Ensure_Archives (Item);
      Delete_Archive (Item, Installing_Name);
      declare
         Created : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class :=
             Item.Archives.Create_File_Of_Kind
               (Installing_Name,
                Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface);
      begin
         Copy.Open (Created.Writable_File_Cap);
         Copy_Open := True;
      end;

      Pending :=
        (Active  => True,
         Archive => To_Unbounded_String (Installing_Name),
         others  => <>);

      Source.Open (Archive.File_Cap);
      Source_Open := True;
      Copy_Bytes (Source, Copy);

      --  The copy's tree. The client of the copy as an archive asks for
      --  its Kinded_Directory, the root of the tree, which Root then
      --  holds. That client is never closed, so that no cap is deleted
      --  twice: its own cap is Copy's File cap, which Copy.Close deletes,
      --  and Root.Close deletes the root's.

      declare
         Zip : Rose.Interfaces.Archives.Zip_Archive.Client
           .Zip_Archive_Client :=
             Rose.Interfaces.Archives.Zip_Archive.Client.From_Cap
               (Copy.File_Cap);
      begin
         Root.Open (Zip.Kinded_Directory_Cap);
         Root_Open := True;
      end;

      declare
         Text      : constant String := Read_Text (Root, "manifest");
         Manifest  : constant Manifests.Manifest :=
           Manifests.To_Manifest (Text);
         Signature : System.Storage_Elements.Storage_Array
           (1 .. Most_Signature_Bytes);
         Last      : System.Storage_Elements.Storage_Offset;
      begin

         --  1. Verify (section 5): the manifest, the signature, and every
         --  entry against the manifest.

         if not Manifests.Is_Valid (Manifest) then
            raise Constraint_Error
              with "packages: the manifest isn't valid: "
              & Manifests.Problem_Kind'Image (Manifests.Problem (Manifest))
              & " at line "
              & Image (Manifests.Problem_Line (Manifest));
         end if;

         declare
            Index : constant Natural := Root.Find_Entry ("signature");
            Found : File_Clients.File_Client;
         begin
            if Index = 0 then
               raise Constraint_Error with "packages: no signature";
            end if;
            declare
               File : Rose.Interfaces.Files.File.File_Object'Class :=
                 Root.Get_Ordinary_File (Index);
            begin
               Found.Open (File.File_Cap);
            end;
            begin
               Read_Bytes (Found, Signature, Last);
            exception
               when others =>
                  Found.Close;
                  raise;
            end;
            Found.Close;
         end;

         declare
            Name    : constant String := Manifests.Package_Name (Manifest);
            Version : constant String := Manifests.Version (Manifest);
            Major   : constant String := Versions.Major_Of (Version);
            Signer  : constant Natural :=
              Signatures.Signer
                (Signature (1 .. Last), Packages_Build.Keys);
            Result  : constant Signatures.Check_Result :=
              Signatures.Check
                (Manifest_Text => Manifests.Text (Manifest),
                 Signature     => Signature (1 .. Last),
                 Keys          => Packages_Build.Keys,
                 Kind          => Versions.Kind_Of (Version));
            Seen    : Seen_Array (1 .. Manifests.Entry_Count (Manifest)) :=
              [others => False];
         begin
            case Result is
               when Signatures.Verified =>
                  null;
               when Signatures.Untrusted_Key | Signatures.Wrong_Length =>
                  raise Constraint_Error
                    with "packages: not signed by a key that the system "
                    & "trusts";
               when others =>
                  raise Constraint_Error
                    with "packages: the signature doesn't verify: "
                    & Result'Image;
            end case;

            Check_Tree (Root, "", Manifest, Seen);
            if (for some Was_Seen of Seen => not Was_Seen) then
               raise Constraint_Error
                 with "packages: the archive lacks an entry of its "
                 & "manifest";
            end if;

            --  2. The series, the level and the target.

            declare
               Series : constant String :=
                 Image (Rose.Interface_Level.Series_Major) & "."
                 & Image (Rose.Interface_Level.Series_Minor);
            begin
               if Manifests.Series (Manifest) /= Series then
                  raise Constraint_Error
                    with "packages: built for series "
                    & Manifests.Series (Manifest) & ", not " & Series;
               elsif Natural'Value (Manifests.Level (Manifest))
                 > Rose.Interface_Level.Level
               then
                  raise Constraint_Error
                    with "packages: it needs interface level "
                    & Manifests.Level (Manifest);
               elsif Manifests.Target (Manifest) /= Packages_Build.Target
               then
                  raise Constraint_Error
                    with "packages: built for "
                    & Manifests.Target (Manifest);
               end if;
            end;

            --  What isn't installed yet (ADR 0077, sections 10 and 11): a
            --  command with a caps file, another publisher's package of
            --  the same name, and a major that is installed already.

            for C in 1 .. Manifests.Command_Count (Manifest) loop
               if Manifests.Find_Entry
                 (Manifest,
                  "bin/" & Manifests.Command_Name (Manifest, C) & ".caps")
                 /= 0
               then
                  raise Constraint_Error
                    with "packages: the command "
                    & Manifests.Command_Name (Manifest, C)
                    & " asks for caps";
               end if;
            end loop;

            for Other of Table loop
               if Same_Name (Other.Name, Name)
                 and then Other.Key_Id
                   /= Signatures.Key_Id (Packages_Build.Keys (Signer).Point)
               then
                  raise Constraint_Error
                    with "packages: " & Name
                    & " is installed from another publisher";
               end if;
            end loop;

            --  Two packages whose names differ by more than case, but
            --  which give the same archive and exec names, as Foo.Bar
            --  and Foo_Bar give foo-bar, can't both be installed: in
            --  this layer, or in a user's and the system's (ADR 0077,
            --  section 9; #2341).

            declare
               Folded : constant String :=
                 Rose.Packages.Names.Lower_Dashed (Name);

               procedure Check_Collision (Other : Package_Record);

               ---------------------
               -- Check_Collision --
               ---------------------

               procedure Check_Collision (Other : Package_Record) is
               begin
                  if not Same_Name (Other.Name, Name)
                    and then Rose.Packages.Names.Lower_Dashed
                      (To_String (Other.Name)) = Folded
                  then
                     raise Constraint_Error
                       with "packages: " & Name & " can't be installed"
                       & " beside " & To_String (Other.Name)
                       & ": both would be named " & Folded;
                  end if;
               end Check_Collision;

            begin
               for Other of Table loop
                  Check_Collision (Other);
               end loop;
               if not Is_System (Item) then
                  for Other of The_System.Table loop
                     Check_Collision (Other);
                  end loop;
               end if;
            end;

            --  A user's package of a name that the system has must be the
            --  same publisher's, so that a user's copy of a system's major
            --  is the same package (ADR 0077, sections 2 and 10).

            if not Is_System (Item) then
               for Other of The_System.Table loop
                  if Same_Name (Other.Name, Name)
                    and then Other.Key_Id
                      /= Signatures.Key_Id
                           (Packages_Build.Keys (Signer).Point)
                  then
                     raise Constraint_Error
                       with "packages: " & Name
                       & " is installed for everyone from another publisher";
                  end if;
               end loop;
            end if;

            --  An offer is an update to a newer version, or an install of
            --  a new major of a package that the layer has, and leaves
            --  everything else as it is: the update boot never goes back,
            --  never moves a held major, and never brings back a package
            --  that was left out or removed (ADR 0077, sections 8 and 10;
            --  #2088).

            if Mode = Offering then
               declare
                  Index : constant Natural :=
                    Find_Package (Item, Name, Major);
               begin
                  if Index /= 0 then
                     declare
                        Old : constant String :=
                          To_String (Table (Index).Version);
                     begin
                        if Table (Index).Held then
                           Offered := Maintenance.Held;
                        elsif Old = Version then
                           Offered := Maintenance.Current;
                        elsif Versions.Earlier (Version, Old) then
                           Offered := Maintenance.Newer_Installed;
                        else
                           Replacing := True;
                        end if;
                     end;
                  elsif (for some Other of Table =>
                           Same_Name (Other.Name, Name))
                  then
                     Offered := Maintenance.New_Major;
                  else
                     Offered := Maintenance.Not_Installed;
                  end if;
               end;
               if Offered not in Maintenance.Updated | Maintenance.New_Major
               then
                  raise Left_Alone;
               end if;
            end if;

            --  Update replaces an installed major, and Install never
            --  does (ADR 0077, sections 6 and 9; #2086). A held major
            --  stays where it is, and an older version is installed only
            --  if every package in the layer that needs the major allows
            --  it. A need whose lowest version an older server didn't
            --  keep doesn't stop it.

            declare
               Index : constant Natural := Find_Package (Item, Name, Major);
            begin
               if not Replacing and then Index /= 0 then
                  raise Constraint_Error
                    with "packages: " & Name & " " & Major
                    & " is installed: Update replaces its version";
               elsif Replacing and then Index = 0 then
                  raise Constraint_Error
                    with "packages: " & Name & " " & Major
                    & " isn't installed in this layer";
               elsif Replacing then
                  declare
                     Old : constant String :=
                       To_String (Table (Index).Version);
                  begin
                     if Table (Index).Held then
                        raise Constraint_Error
                          with "packages: " & Name & " " & Major
                          & " is held at " & Old;
                     elsif Old = Version then
                        raise Constraint_Error
                          with "packages: " & Name & " " & Old
                          & " is installed already";
                     elsif Versions.Earlier (Version, Old) then
                        for Other of Table loop
                           for Need of Other.Needs loop
                              if Same_Name (Need.Name, Name)
                                and then Same_Text (Need.Major, Major)
                                and then Length (Need.Version) > 0
                                and then Versions.Earlier
                                  (Version, To_String (Need.Version))
                              then
                                 raise Constraint_Error
                                   with "packages: "
                                   & To_String (Other.Name) & " "
                                   & To_String (Other.Major) & " needs "
                                   & Name & " "
                                   & To_String (Need.Version);
                              end if;
                           end loop;
                        end loop;
                     end if;
                  end;
               end if;
            end;

            --  3. What it needs, in this layer, or for a user's, in the
            --  system's.

            for N in 1 .. Manifests.Needs_Count (Manifest) loop
               declare
                  Need_Name  : constant String :=
                    Manifests.Needs_Package (Manifest, N);
                  Need_Major : constant String :=
                    Manifests.Needs_Major (Manifest, N);
                  Own        : constant Natural :=
                    Find_Package (Item, Need_Name, Need_Major);
                  System_Has : constant Natural :=
                    (if Own /= 0 or else Is_System (Item) then 0
                     else Find_Package (The_System, Need_Name, Need_Major));
                  Found      : constant Unbounded_String :=
                    (if Own /= 0 then Table (Own).Version
                     elsif System_Has /= 0
                     then The_System.Table (System_Has).Version
                     else Null_Unbounded_String);
               begin
                  if Found = Null_Unbounded_String
                    or else Versions.Earlier
                      (To_String (Found),
                       Manifests.Needs_Version (Manifest, N))
                  then
                     raise Constraint_Error
                       with "packages: it needs "
                       & Manifests.Needs_Package (Manifest, N) & " "
                       & Manifests.Needs_Version (Manifest, N);
                  end if;
                  Installed.Needs.Append
                    (Need_Record'
                       (Name    => To_Unbounded_String
                          (Manifests.Needs_Package (Manifest, N)),
                        Major   => To_Unbounded_String
                          (Manifests.Needs_Major (Manifest, N)),
                        Version => To_Unbounded_String
                          (Manifests.Needs_Version (Manifest, N))));
               end;
            end loop;

            for C in 1 .. Manifests.Command_Count (Manifest) loop
               declare
                  Command : constant String :=
                    Manifests.Command_Name (Manifest, C);
                  Program : constant String :=
                    Exec_Name (Item, Name, Major, Version, Command);
               begin
                  if Program'Length > Exec_Name_Length then
                     raise Constraint_Error
                       with "packages: the name of the command " & Command
                       & " is too long for exec";
                  end if;
               end;
            end loop;

            --  An update keeps the name that the major was installed
            --  with, which may differ from this one in case (#2341).

            Installed.Name :=
              (if Replacing
               then Table (Find_Package (Item, Name, Major)).Name
               else To_Unbounded_String (Name));
            Installed.Major := To_Unbounded_String (Major);
            Installed.Version := To_Unbounded_String (Version);
            Installed.Key_Id :=
              Signatures.Key_Id (Packages_Build.Keys (Signer).Point);

            --  Its library directory, which for the system goes in the
            --  folder of its package, as its major, which the folder
            --  mustn't have already, unless this replaces the version
            --  that has it. The folders are made now if they are new,
            --  and Abandon removes them again. A user's package's
            --  library is found through the user's layer alone.

            declare
               Index : constant Natural := Root.Find_Entry ("library");
            begin
               if Index /= 0 and then Is_System (Item)
                 and then not Replacing
               then
                  Pending.Name := To_Unbounded_String (Name);
                  Pending.Major := To_Unbounded_String (Major);
                  declare
                     Folder : Linking_Clients.Linking_Directory_Client;
                     Taken  : Boolean;
                  begin
                     Open_Folder
                       (Folder,
                        Ensure_Folder
                          (Rose.Packages.Names.Package_Path (Name)));
                     begin
                        Taken := Folder.Find_Entry (Major) /= 0;
                     exception
                        when others =>
                           Folder.Close;
                           raise;
                     end;
                     Folder.Close;
                     if Taken then
                        raise Constraint_Error
                          with "packages: the library has "
                          & Rose.Packages.Names.Major_Path (Name, Major)
                          & " already";
                     end if;
                  end;
               end if;

               if Index /= 0 then
                  declare
                     Found : Directories.Directory_Object'Class :=
                       Root.Get_Directory (Index);
                  begin
                     Installed.Library := Found.Directory_Cap;
                  end;
               end if;
            end;

            --  The archive's own name, which a file left over from an
            --  install that failed may have.

            Delete_Archive (Item, Archive_Name (Name, Major, Version));
            Item.Archives.Rename
              (Installing_Name, Archive_Name (Name, Major, Version));
            Pending.Name := To_Unbounded_String (Name);
            Pending.Major := To_Unbounded_String (Major);
            Pending.Archive :=
              To_Unbounded_String (Archive_Name (Name, Major, Version));
            Pending.Version := To_Unbounded_String (Version);

            --  The exec names of the version that this replaces, which
            --  are retired once the table has this one, and on Restored
            --  if the checkpoint caught it in between.

            if Replacing then
               declare
                  Old : Package_Record renames
                    Table (Find_Package (Item, Name, Major));
               begin
                  for Command of Old.Commands loop
                     Pending.Replaced.Append
                       (To_Unbounded_String
                          (Exec_Name
                             (Item, Name, Major, To_String (Old.Version),
                              To_String (Command.Name))));
                  end loop;
               end;
            end if;

            --  5. The executables, which nothing can find yet.

            Install_Commands (Item, Root, Manifest, Installed);
         end;
      end;

      --  6. Visible in one step: the table has it from here. An update
      --  takes the old version's place, so that the package keeps its
      --  short names, and then the old version's programs are retired,
      --  and its caps go. Its archive is kept, as the record's Previous,
      --  in place of the one before it.

      if Replacing then
         declare
            Index : constant Positive :=
              Find_Package
                (Item, To_String (Installed.Name),
                 To_String (Installed.Major));
            Old   : constant Package_Record := Table (Index);
         begin
            Installed.Previous :=
              To_Unbounded_String
                (Archive_Name
                   (To_String (Old.Name), To_String (Old.Major),
                    To_String (Old.Version)));
            Table (Index) := Installed;
            Committed := True;

            if Is_System (Item) then
               Link_Library (Index);
            end if;

            for Name of Pending.Replaced loop
               Retire (To_String (Name));
            end loop;
            for Command of Old.Commands loop
               Rose.System_Calls.Delete_Cap (Command.Launch);
            end loop;
            if Old.Library /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Old.Library);
            end if;
            if Length (Old.Previous) > 0
              and then Old.Previous /= Pending.Archive
            then
               Delete_Archive (Item, To_String (Old.Previous));
            end if;
         end;
      else
         Table.Append (Installed);
         Committed := True;

         if Is_System (Item) then
            Link_Library (Table.Last_Index);
         end if;
      end if;
      Pending := (others => <>);

      --  The package is installed, so nothing after this fails the call.

      Close_All (Succeeded => True);
      return Offered;
   exception
      when Busy =>
         raise Constraint_Error with "packages: an install is pending";
      when Left_Alone =>
         Close_All (Succeeded => True);
         Abandon (Item);
         return Offered;
      when others =>
         Close_All (Succeeded => False);
         if not Committed then
            for Command of Installed.Commands loop
               Rose.System_Calls.Delete_Cap (Command.Launch);
            end loop;
            if Installed.Library /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Installed.Library);
            end if;
            Abandon (Item);
         end if;
         raise;
   end Install_Archive;

   ----------------------
   -- Install_Commands --
   ----------------------

   procedure Install_Commands
     (Layer     : in out Layer_Object;
      Root      : in out Directory_Clients.Directory_Client;
      Manifest  : Manifests.Manifest;
      Installed : in out Package_Record)
   is
      Bin_Index : constant Natural := Root.Find_Entry ("bin");
      Bin       : Directory_Clients.Directory_Client;
      Bin_Open  : Boolean := False;
   begin
      if Manifests.Command_Count (Manifest) = 0 then
         return;
      elsif Bin_Index = 0 then
         raise Constraint_Error with "packages: no bin directory";
      end if;

      declare
         Found : Directories.Directory_Object'Class :=
           Root.Get_Directory (Bin_Index);
      begin
         Bin.Open (Found.Directory_Cap);
      end;

      Bin_Open := True;

      for C in 1 .. Manifests.Command_Count (Manifest) loop
         declare
            Command : constant String := Manifests.Command_Name (Manifest, C);
            Name    : constant String :=
              Exec_Name
                (Layer,
                 To_String (Installed.Name), To_String (Installed.Major),
                 To_String (Installed.Version), Command);
            Index   : constant Natural := Bin.Find_Entry (Command);
            File    : File_Clients.File_Client;
            Reader  : Reader_Clients.Releasable_Reader_Client;
         begin
            if Index = 0 then
               raise Constraint_Error with "packages: no bin/" & Command;
            end if;

            declare
               Found : Rose.Interfaces.Files.File.File_Object'Class :=
                 Bin.Get_Ordinary_File (Index);
            begin
               File.Open (Found.File_Cap);
            end;

            begin
               declare
                  Opened : Readers.Releasable_Reader_Object'Class :=
                    File.Open_Reader;
               begin
                  Reader.Open (Opened.Releasable_Reader_Cap);
               end;
            exception
               when others =>
                  File.Close;
                  raise;
            end;

            begin
               Layer.Pending.Names.Append (To_Unbounded_String (Name));

               --  A user's programs are reserved from the user's packages
               --  bank, and so charged to the user (ADR 0077, section 3;
               --  #2076). Update_In_Bank installs a program whose name
               --  exec doesn't have, and a layer's exec names are its own.

               if Is_System (Layer) then
                  declare
                     Launch : Launches.Launch_Object'Class :=
                       Exec.Install
                         (Executable   => Reader,
                          Name         => Name,
                          Install_Caps => Rose.Capabilities.Null_Capability);
                  begin
                     Installed.Commands.Append
                       (Command_Record'
                          (Name   => To_Unbounded_String (Command),
                           Launch => Launch.Launch_Cap));
                  end;
               else
                  declare
                     Bank   : Rose.Interfaces.Storage.Bank.Client
                       .Bank_Client :=
                         Rose.Interfaces.Storage.Bank.Client.From_Cap
                           (Layer.Bank);
                     Launch : Launches.Launch_Object'Class :=
                       Exec.Update_In_Bank
                         (Executable   => Reader,
                          Name         => Name,
                          Install_Caps => Rose.Capabilities.Null_Capability,
                          Bank         => Bank);
                  begin
                     Installed.Commands.Append
                       (Command_Record'
                          (Name   => To_Unbounded_String (Command),
                           Launch => Launch.Launch_Cap));
                  end;
               end if;
            exception
               when others =>
                  Reader.Close;
                  File.Close;
                  raise;
            end;

            Reader.Close;
            File.Close;
         end;
      end loop;

      Bin.Close;
   exception
      when others =>
         if Bin_Open then
            Bin.Close;
         end if;
         raise;
   end Install_Commands;

   ------------------
   -- Installed_At --
   ------------------

   overriding function Installed_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String
   is
      Table : Package_Vectors.Vector renames Item.Table;

      function Before (Left, Right : Positive) return Boolean;
      --  Package Left comes before package Right: by name, then major.

      package Index_Vectors is
        new Ada.Containers.Vectors (Positive, Positive);
      package Index_Sorting is new Index_Vectors.Generic_Sorting (Before);

      ------------
      -- Before --
      ------------

      function Before (Left, Right : Positive) return Boolean is
         Left_Name  : constant String := To_String (Table (Left).Name);
         Right_Name : constant String := To_String (Table (Right).Name);
      begin
         return Left_Name < Right_Name
           or else (Left_Name = Right_Name
                    and then Versions.Major_Less
                      (To_String (Table (Left).Major),
                       To_String (Table (Right).Major)));
      end Before;

      Order : Index_Vectors.Vector;
   begin
      for P in 1 .. Table.Last_Index loop
         Order.Append (P);
      end loop;
      Index_Sorting.Sort (Order);

      if Position > Order.Last_Index then
         return "";
      end if;

      declare
         Found : Package_Record renames Table (Order (Position));
      begin
         return To_String (Found.Name) & " " & To_String (Found.Major)
           & " " & To_String (Found.Version);
      end;
   end Installed_At;

   -------------
   -- Is_Held --
   -------------

   overriding function Is_Held
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Boolean
   is
      Index : constant Natural := Find_Package (Item, Name, Major);
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      end if;
      return Item.Table (Index).Held;
   end Is_Held;

   --------------
   -- Layer_Of --
   --------------

   function Layer_Of (Number : Natural) return Layer_Access is
   begin
      if Number = 0 then
         return The_System'Access;
      end if;
      return Users (Number);
   end Layer_Of;

   -------------
   -- Leaf_Of --
   -------------

   function Leaf_Of (Path : String) return String is
   begin
      for Index in reverse Path'Range loop
         if Path (Index) = '/' then
            return Path (Index + 1 .. Path'Last);
         end if;
      end loop;
      return Path;
   end Leaf_Of;

   -------------
   -- Library --
   -------------

   --  A user's layer answers from the user's packages, then from the
   --  system's (ADR 0077, section 3).

   overriding function Library
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Directories.Directory_Object'Class
   is
      Own   : constant Natural := Find_Package (Item, Name, Major);
      Layer : constant Layer_Access :=
        (if Own /= 0 or else Is_System (Item) then Layer_Of (Item.Number)
         else The_System'Access);
      Index : constant Natural :=
        (if Own /= 0 then Own else Find_Package (Layer.all, Name, Major));
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      elsif Layer.Table (Index).Library = Rose.Capabilities.Null_Capability
      then
         raise Constraint_Error
           with "packages: " & Name & " " & Major & " has no library";
      end if;

      return Directory_Clients.From_Cap (Layer.Table (Index).Library);
   end Library;

   ------------------
   -- Link_Library --
   ------------------

   procedure Link_Library (Index : Positive) is
      Item : Package_Record renames The_System.Table (Index);
   begin
      if Item.Library = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         Tree   : Directory_Clients.Directory_Client :=
           Directory_Clients.From_Cap (Item.Library);
         Folder : Linking_Clients.Linking_Directory_Client;
      begin
         Open_Folder
           (Folder,
            Ensure_Folder
              (Rose.Packages.Names.Package_Path (To_String (Item.Name))));
         begin
            if Folder.Find_Entry (To_String (Item.Major)) /= 0 then
               Folder.Delete_Directory (To_String (Item.Major));
            end if;
            Folder.Add_Read_Only_Directory (To_String (Item.Major), Tree);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Folder.Close;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error | Constraint_Error =>
         null;
   end Link_Library;

   -------------
   -- Name_At --
   -------------

   --  The table's names, T (1) .. T (N) in order, are at positions
   --  First_Position (T (I)) + I - 1 of the registry's, which moves the
   --  registry's names after each one along by one.

   overriding function Name_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String
   is
      Names  : constant String_Vectors.Vector := Table_Names (Item);
      Before : Natural := 0;
   begin
      for I in 1 .. Names.Last_Index loop
         declare
            At_Position : constant Positive :=
              Commands.First_Position (To_String (Names (I))) + I - 1;
         begin
            if At_Position = Position then
               return To_String (Names (I));
            elsif At_Position < Position then
               Before := Before + 1;
            end if;
         end;
      end loop;

      return Commands.Name_At (Position - Before);
   end Name_At;

   -------------
   -- Need_At --
   -------------

   overriding function Need_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String
   is
      Table : Package_Vectors.Vector renames Item.Table;

      function Before (Left, Right : Positive) return Boolean;
      --  Package Left comes before package Right: by name, then major.

      package Index_Vectors is
        new Ada.Containers.Vectors (Positive, Positive);
      package Index_Sorting is new Index_Vectors.Generic_Sorting (Before);

      ------------
      -- Before --
      ------------

      function Before (Left, Right : Positive) return Boolean is
         Left_Name  : constant String := To_String (Table (Left).Name);
         Right_Name : constant String := To_String (Table (Right).Name);
      begin
         return Left_Name < Right_Name
           or else (Left_Name = Right_Name
                    and then Versions.Major_Less
                      (To_String (Table (Left).Major),
                       To_String (Table (Right).Major)));
      end Before;

      Order : Index_Vectors.Vector;
      Count : Natural := 0;
   begin
      for P in 1 .. Table.Last_Index loop
         Order.Append (P);
      end loop;
      Index_Sorting.Sort (Order);

      for P of Order loop
         for Need of Table (P).Needs loop
            Count := Count + 1;
            if Count = Position then
               return To_String (Table (P).Name) & " "
                 & To_String (Table (P).Major) & " "
                 & To_String (Need.Name) & " "
                 & To_String (Need.Major)
                 & (if Length (Need.Version) = 0 then ""
                    else " " & To_String (Need.Version));
            end if;
         end loop;
      end loop;

      return "";
   end Need_At;

   -----------
   -- Offer --
   -----------

   overriding function Offer
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
      return Maintenance.Offer_Result
   is
   begin
      return Install_Archive (Item, Archive, Offering);
   end Offer;

   -----------------
   -- Open_Folder --
   -----------------

   procedure Open_Folder
     (Folder : out Linking_Clients.Linking_Directory_Client;
      Link   : Rose.Capabilities.Capability)
   is
      None : constant Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;

      function Bound
        (Id : Rose.Objects.Endpoint_Id)
         return Rose.Capabilities.Capability
      is (Rose.System_Calls.Bound_Cap (Link, Id));

   begin
      Linking_Clients.Open_Cap_Set
        (Client                  => Folder,
         Entry_Count             => Bound (Linking.Entry_Count_Endpoint),
         Entry_Name              => None,
         Entry_Kind_Of           => None,
         Find_Entry              => Bound (Linking.Find_Entry_Endpoint),
         Get_Branch              => None,
         Get_Leaf                => None,
         Created                 => None,
         Modified                => None,
         Entry_File_Kind         => None,
         Entry_Size              => None,
         Entry_Created           => None,
         Entry_Modified          => None,
         Get_Ordinary_File       => None,
         Get_Directory           => None,
         Get_Special_Reader      => None,
         Get_Writable_File       => None,
         Get_Fixed_Directory     => None,
         Get_Special_File        => None,
         Get_Writable_Directory  => None,
         Create_File             => None,
         Create_Directory        =>
           Bound (Linking.Create_Directory_Endpoint),
         Rename                  => None,
         Delete_File             => None,
         Delete_Directory        =>
           Bound (Linking.Delete_Directory_Endpoint),
         Add_Special_File        => None,
         Add_Directory           => None,
         Add_Read_Only_Directory =>
           Bound (Linking.Add_Read_Only_Directory_Endpoint));
   end Open_Folder;

   ------------------
   -- Open_Library --
   ------------------

   procedure Open_Library (Root : out Directory_Clients.Directory_Client) is
      None : constant Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;

      function Bound
        (Id : Rose.Objects.Endpoint_Id)
         return Rose.Capabilities.Capability
      is (Rose.System_Calls.Bound_Cap (Library_Root, Id));

   begin
      Directory_Clients.Open_Cap_Set
        (Client             => Root,
         Entry_Count        => Bound (Linking.Entry_Count_Endpoint),
         Entry_Name         => None,
         Entry_Kind_Of      => None,
         Find_Entry         => Bound (Linking.Find_Entry_Endpoint),
         Get_Branch         => None,
         Get_Leaf           => None,
         Created            => None,
         Modified           => None,
         Entry_File_Kind    => Bound (Linking.Entry_File_Kind_Endpoint),
         Entry_Size         => None,
         Entry_Created      => None,
         Entry_Modified     => None,
         Get_Ordinary_File  => None,
         Get_Directory      => Bound (Linking.Get_Directory_Endpoint),
         Get_Special_Reader => None);
   end Open_Library;

   ---------------
   -- Parent_Of --
   ---------------

   function Parent_Of (Path : String) return String is
   begin
      for Index in reverse Path'Range loop
         if Path (Index) = '/' then
            return Path (Path'First .. Index - 1);
         end if;
      end loop;
      return "";
   end Parent_Of;

   -------------------
   -- Prune_Folders --
   -------------------

   procedure Prune_Folders (Path : String) is
      Index  : constant Natural := Find_Folder (Path);
      Folder : Linking_Clients.Linking_Directory_Client;
      Empty  : Boolean := False;
   begin
      if Index = 0 or else not Folders (Index).Made then
         return;
      end if;

      Open_Folder (Folder, Folders (Index).Link);
      begin
         Empty := Folder.Entry_Count = 0;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;
      Folder.Close;

      if not Empty then
         return;
      end if;

      declare
         Parent : Linking_Clients.Linking_Directory_Client;
      begin
         Open_Folder (Parent, Folder_Cap (Parent_Of (Path)));
         begin
            Parent.Delete_Directory (Leaf_Of (Path));
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Parent.Close;
               return;
         end;
         Parent.Close;
      end;

      Rose.System_Calls.Delete_Cap (Folders (Index).Link);
      Folders.Delete (Index);
      Prune_Folders (Parent_Of (Path));
   end Prune_Folders;

   ----------------
   -- Read_Bytes --
   ----------------

   procedure Read_Bytes
     (File   : in out File_Clients.File_Client;
      Result : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
   is
      Reader : Reader_Clients.Releasable_Reader_Client;
      Got    : Ada.Streams.Stream_Element_Offset;
   begin
      declare
         Opened : Readers.Releasable_Reader_Object'Class := File.Open_Reader;
      begin
         Reader.Open (Opened.Releasable_Reader_Cap);
      end;

      Last := Result'First - 1;
      begin
         loop
            Reader.Read (Buffer, Got);
            exit when Got < Buffer'First;
            if Last + System.Storage_Elements.Storage_Offset (Got)
              > Result'Last
            then
               raise Constraint_Error with "packages: a file is too long";
            end if;
            for I in Buffer'First .. Got loop
               Last := Last + 1;
               Result (Last) := System.Storage_Elements.Storage_Element
                 (Buffer (I));
            end loop;
         end loop;
      exception
         when others =>
            Reader.Close;
            raise;
      end;
      Reader.Close;
   end Read_Bytes;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
      Count   : Natural;

      function Next_Text return Unbounded_String
      is (To_Unbounded_String (String'Input (Stream)));
      --  The next string of the state.

   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 | 3 | 4 | 5 | Format then
         raise Rose.Replacement.Bad_State with "packages: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, System_Id);

      if Version = 1 then
         Natural'Read (Stream, Count);
         if Count /= 0 then
            raise Rose.Replacement.Bad_State
              with "packages: format 1 with packages";
         end if;
         Taken_Over := True;
         return;
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Read_Table (Stream, Named, The_System, "", Version);

      if Version >= 3 then
         Natural'Read (Stream, Count);
         for F in 1 .. Count loop
            declare
               Item : Folder_Record;
            begin
               Item.Path := Next_Text;
               Boolean'Read (Stream, Item.Made);
               Item.Link := Named.Cap ("folder." & Image (F));
               if Item.Link = Rose.Capabilities.Null_Capability then
                  raise Rose.Replacement.Bad_State
                    with "packages: a folder's cap is missing";
               end if;
               Folders.Append (Item);
            end;
         end loop;
      end if;

      if Version >= 4 then
         Natural'Read (Stream, Count);
         for R in 1 .. Count loop
            declare
               Item : Index_Record;
            begin
               Item.Source := Next_Text;
               Item.Series := Next_Text;
               Item.Target := Next_Text;
               Item.Text := Next_Text;
               if not Index_Checks.Is_Record (To_String (Item.Text)) then
                  raise Rose.Replacement.Bad_State
                    with "packages: an index record is damaged";
               end if;
               Index_Records.Append (Item);
            end;
         end loop;
      end if;

      --  The users' layers (#2083), which Create_Server attaches with
      --  their identifiers.

      if Version >= 5 then
         Rose.Objects.Capability_Identifier'Read (Stream, Layers_Id);
         Natural'Read (Stream, Count);
         for U in 1 .. Count loop
            declare
               Layer  : constant Layer_Access := new Layer_Object;
               Prefix : constant String := "u" & Image (U) & ".";
               Home   : constant Rose.Capabilities.Capability :=
                 Named.Cap (Prefix & "home");
            begin
               Natural'Read (Stream, Layer.Number);
               Layer.User := Next_Text;
               Rose.Objects.Capability_Identifier'Read (Stream, Layer.Id);
               Boolean'Read (Stream, Layer.Made);
               Layer.Bank := Named.Cap (Prefix & "bank");
               if Layer.Number /= U
                 or else Home = Rose.Capabilities.Null_Capability
                 or else Layer.Bank = Rose.Capabilities.Null_Capability
               then
                  raise Rose.Replacement.Bad_State
                    with "packages: a user's layer is damaged";
               end if;
               Layer.Home.Open (Home);
               if Layer.Made then
                  declare
                     Archives : constant Rose.Capabilities.Capability :=
                       Named.Cap (Prefix & "archives");
                  begin
                     if Archives = Rose.Capabilities.Null_Capability then
                        raise Rose.Replacement.Bad_State
                          with "packages: a user's archives are missing";
                     end if;
                     Layer.Archives.Open (Archives);
                  end;
               end if;
               Read_Table (Stream, Named, Layer.all, Prefix, Version);
               Users.Append (Layer);
            end;
         end loop;
      end if;

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Read_Table --
   ----------------

   procedure Read_Table
     (Stream  : not null access Ada.Streams.Root_Stream_Type'Class;
      Named   : Rose.Replacement.Named_Caps;
      Layer   : in out Layer_Object;
      Prefix  : String;
      Version : Rose.Words.Word_32)
   is
      Pending : Pending_Record renames Layer.Pending;
      Count   : Natural;

      function Next_Text return Unbounded_String
      is (To_Unbounded_String (String'Input (Stream)));
      --  The next string of the state.

   begin
      Natural'Read (Stream, Count);

      for P in 1 .. Count loop
         declare
            Package_Prefix : constant String := Prefix & Image (P);
            Item           : Package_Record;
            Has_Library    : Boolean;
            Number         : Natural;
         begin
            Item.Name := Next_Text;
            Item.Major := Next_Text;
            Item.Version := Next_Text;
            Rose.Crypto.SHA_256.Digest'Read (Stream, Item.Key_Id);
            Boolean'Read (Stream, Has_Library);
            if Has_Library then
               Item.Library := Named.Cap (Package_Prefix & ".library");
            end if;
            Natural'Read (Stream, Number);
            for C in 1 .. Number loop
               Item.Commands.Append
                 (Command_Record'(Name   => Next_Text,
                   Launch =>
                     Named.Cap
                       (Package_Prefix & ".command." & Image (C))));
            end loop;
            Natural'Read (Stream, Number);
            for N in 1 .. Number loop
               declare
                  Need_Name  : constant Unbounded_String := Next_Text;
                  Need_Major : constant Unbounded_String := Next_Text;
                  Lowest     : constant Unbounded_String :=
                    (if Version >= 6 then Next_Text
                     else Null_Unbounded_String);
               begin
                  Item.Needs.Append
                    (Need_Record'(Name    => Need_Name,
                                  Major   => Need_Major,
                                  Version => Lowest));
               end;
            end loop;
            if Version >= 6 then
               Boolean'Read (Stream, Item.Held);
               Item.Previous := Next_Text;
            end if;
            if (Has_Library
                and then Item.Library = Rose.Capabilities.Null_Capability)
              or else (for some Command of Item.Commands =>
                         Command.Launch = Rose.Capabilities.Null_Capability)
            then
               raise Rose.Replacement.Bad_State
                 with "packages: a package's cap is missing";
            end if;
            Layer.Table.Append (Item);
         end;
      end loop;

      Boolean'Read (Stream, Pending.Active);
      if Pending.Active then
         Pending.Name := Next_Text;
         Pending.Major := Next_Text;
         Pending.Archive := Next_Text;
         Natural'Read (Stream, Count);
         for I in 1 .. Count loop
            Pending.Names.Append (Next_Text);
         end loop;
         if Version >= 6 then
            Pending.Version := Next_Text;
            Natural'Read (Stream, Count);
            for I in 1 .. Count loop
               Pending.Replaced.Append (Next_Text);
            end loop;
         end if;
      end if;
   end Read_Table;

   ---------------
   -- Read_Text --
   ---------------

   function Read_Text
     (Root : in out Directory_Clients.Directory_Client;
      Name : String)
      return String
   is
      Index : constant Natural := Root.Find_Entry (Name);
      File  : File_Clients.File_Client;
   begin
      if Index = 0 then
         raise Constraint_Error with "packages: no " & Name;
      elsif Root.Entry_File_Kind (Index) /= Directories.Ordinary_File then
         raise Constraint_Error with "packages: " & Name & " isn't a file";
      end if;

      declare
         Found : Rose.Interfaces.Files.File.File_Object'Class :=
           Root.Get_Ordinary_File (Index);
      begin
         File.Open (Found.File_Cap);
      end;

      declare
         Text : constant String := File_Text (File, Name);
      begin
         File.Close;
         return Text;
      end;
   exception
      when others =>
         File.Close;
         raise;
   end Read_Text;

   ---------------
   -- Record_Of --
   ---------------

   function Record_Of (Source, Series, Target : String) return Natural is
   begin
      for I in 1 .. Index_Records.Last_Index loop
         declare
            Item : Index_Record renames Index_Records (I);
         begin
            if To_String (Item.Source) = Source
              and then To_String (Item.Series) = Series
              and then To_String (Item.Target) = Target
            then
               return I;
            end if;
         end;
      end loop;
      return 0;
   end Record_Of;

   ------------------
   -- Registry_Has --
   ------------------

   function Registry_Has (Name : String) return Boolean is
   begin
      return Commands.Name_At (Commands.First_Position (Name)) = Name;
   end Registry_Has;

   ------------
   -- Remove --
   ------------

   --  A package in a later layer, another user's, doesn't stop a removal
   --  (ADR 0077, section 6).

   overriding procedure Remove
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
   is
      Table : Package_Vectors.Vector renames Item.Table;
      Index : constant Natural := Find_Package (Item, Name, Major);
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      end if;

      for Other of Table loop
         for Need of Other.Needs loop
            if Same_Name (Need.Name, Name)
              and then Same_Text (Need.Major, Major)
            then
               raise Constraint_Error
                 with "packages: " & To_String (Other.Name) & " "
                 & To_String (Other.Major) & " needs " & Name & " "
                 & Major;
            end if;
         end loop;
      end loop;

      declare
         Removed : constant Package_Record := Table (Index);
         Version : constant String := To_String (Removed.Version);
      begin

         --  Lookups stop finding it here (ADR 0077, section 6).

         Table.Delete (Index);

         for Command of Removed.Commands loop
            Retire (Exec_Name (Item, Name, Major, Version,
                    To_String (Command.Name)));
            Rose.System_Calls.Delete_Cap (Command.Launch);
         end loop;

         --  Only the system's packages are linked into the library.

         if Removed.Library /= Rose.Capabilities.Null_Capability
           and then Is_System (Item)
         then
            declare
               Path   : constant String :=
                 Rose.Packages.Names.Package_Path (Name);
               Link   : constant Rose.Capabilities.Capability :=
                 Folder_Cap (Path);
               Folder : Linking_Clients.Linking_Directory_Client;
            begin
               if Link /= Rose.Capabilities.Null_Capability then
                  Open_Folder (Folder, Link);
                  begin
                     Folder.Delete_Directory (Major);
                  exception
                     when Rose.Interfaces.Objects.Invocation_Error =>
                        null;
                  end;
                  Folder.Close;
               end if;
               Prune_Folders (Path);
            end;
         end if;

         if Removed.Library /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Removed.Library);
         end if;

         Delete_Archive (Item, Archive_Name (Name, Major, Version));
         if Length (Removed.Previous) > 0 then
            Delete_Archive (Item, To_String (Removed.Previous));
         end if;
      end;
   end Remove;

   -------------
   -- Resolve --
   -------------

   procedure Resolve
     (Layer         : Layer_Object;
      Name          : String;
      Owner         : out Natural;
      Package_Index : out Natural;
      Command_Index : out Natural)
   is
   begin
      Owner := 0;
      Find_In_Table (The_System, Name, Package_Index, Command_Index);

      if Is_System (Layer) then
         return;
      elsif Package_Index = 0 then
         Owner := Layer.Number;
         Find_In_Table (Layer, Name, Package_Index, Command_Index);
         return;
      end if;

      --  The system's command, unless the user has the same package and
      --  major from the same key, and so chose their own version of it
      --  (ADR 0077, sections 2 and 10).

      declare
         Found : Package_Record renames The_System.Table (Package_Index);
         Own   : constant Natural :=
           Find_Package
             (Layer, To_String (Found.Name), To_String (Found.Major));
      begin
         if Own = 0
           or else Layer.Table (Own).Key_Id /= Found.Key_Id
         then
            return;
         end if;

         for C in 1 .. Layer.Table (Own).Commands.Last_Index loop
            if Layer.Table (Own).Commands (C).Name
              = Found.Commands (Command_Index).Name
            then
               Owner := Layer.Number;
               Package_Index := Own;
               Command_Index := C;
               return;
            end if;
         end loop;
      end;
   end Resolve;

   ---------------------
   -- Restore_Pending --
   ---------------------

   procedure Restore_Pending (Layer : in out Layer_Object) is
      Pending : Pending_Record renames Layer.Pending;
   begin
      if not Pending.Active then
         return;
      end if;

      declare
         Index : constant Natural :=
           Find_Package
             (Layer, To_String (Pending.Name), To_String (Pending.Major));
      begin
         if Index /= 0
           and then (Length (Pending.Version) = 0
                     or else Layer.Table (Index).Version = Pending.Version)
         then
            if Is_System (Layer) then
               Link_Library (Index);
            end if;
            for Name of Pending.Replaced loop
               Retire (To_String (Name));
            end loop;
            Pending := (others => <>);
         else
            Abandon (Layer);
         end if;
      end;
   end Restore_Pending;

   --------------
   -- Restored --
   --------------

   --  An install that the checkpoint caught before the package reached
   --  its layer's table is undone; one that had reached it only needs, for
   --  the system, its library linked (ADR 0077, section 5).

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin
      Restore_Pending (The_System);
      for Layer of Users loop
         Restore_Pending (Layer.all);
      end loop;
   end Restored;

   ------------
   -- Retire --
   ------------

   procedure Retire (Name : String) is
   begin
      Exec.Retire (Name);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Retire;

   --------------------
   -- Running_Series --
   --------------------

   function Running_Series return String is
   begin
      return Image (Rose.Interface_Level.Series_Major) & "."
        & Image (Rose.Interface_Level.Series_Minor);
   end Running_Series;

   ---------------
   -- Same_Name --
   ---------------

   function Same_Name
     (Left  : Unbounded_String;
      Right : String)
      return Boolean
   is
   begin
      return Ada.Characters.Handling.To_Lower (To_String (Left))
        = Ada.Characters.Handling.To_Lower (Right);
   end Same_Name;

   ---------------
   -- Same_Text --
   ---------------

   function Same_Text
     (Left  : Unbounded_String;
      Right : String)
      return Boolean
   is
   begin
      return To_String (Left) = Right;
   end Same_Text;

   -----------------
   -- Source_Keys --
   -----------------

   function Source_Keys
     (Source : String)
      return Signatures.Trusted_Key_Array
   is
      use type Sources.Key_Check;

      No_Keys : Signatures.Trusted_Key_Array (1 .. 0);

      function Below
        (Directory : in out Directory_Clients.Directory_Client;
         Path      : String)
         return Signatures.Trusted_Key_Array;
      --  The keys, from Directory, whose path below the library is Path:
      --  Directory is closed, and each directory below it is opened in
      --  turn, down to Sources_Path, where the source's keys are read.

      function Keys_Of
        (Directory : in out Directory_Clients.Directory_Client)
         return Signatures.Trusted_Key_Array;
      --  The keys of the source, from Directory, the settings' sources:
      --  none if it isn't in their order.

      function Use_Of (Text : String) return Signatures.Key_Use;
      --  The key use whose name is Text: test, release or nightly.

      -----------
      -- Below --
      -----------

      function Below
        (Directory : in out Directory_Clients.Directory_Client;
         Path      : String)
         return Signatures.Trusted_Key_Array
      is
         Slash : Natural := 0;
      begin
         if Path = "" then
            return Result : constant Signatures.Trusted_Key_Array :=
              Keys_Of (Directory)
            do
               Directory.Close;
            end return;
         end if;

         for I in Path'Range loop
            if Path (I) = '/' then
               Slash := I;
               exit;
            end if;
         end loop;

         declare
            Name  : constant String :=
              (if Slash = 0 then Path else Path (Path'First .. Slash - 1));
            Rest  : constant String :=
              (if Slash = 0 then "" else Path (Slash + 1 .. Path'Last));
            Index : constant Natural := Directory.Find_Entry (Name);
            Child : Directory_Clients.Directory_Client;
         begin
            if Index = 0
              or else Directory.Entry_File_Kind (Index)
                        /= Directories.Directory
            then
               Directory.Close;
               return No_Keys;
            end if;

            declare
               Found : Directories.Directory_Object'Class :=
                 Directory.Get_Directory (Index);
            begin
               Child.Open (Found.Directory_Cap);
            end;
            Directory.Close;
            return Below (Child, Rest);
         end;
      end Below;

      -------------
      -- Keys_Of --
      -------------

      function Keys_Of
        (Directory : in out Directory_Clients.Directory_Client)
         return Signatures.Trusted_Key_Array
      is
         function Leaf (Text : String) return String
         is (if Text'Length > 0 and then Text (Text'Last) = Character'Val (10)
             then Text (Text'First .. Text'Last - 1) else Text);
         --  Text without the line feed that ends a leaf's file.

         Order  : constant String :=
           (if Directory.Find_Entry ("order") = 0 then ""
            else Leaf (Read_Text (Directory, "order")));
         Listed : Boolean := False;
      begin
         for I in 1 .. Sources.Word_Count (Order) loop
            Listed := Listed or else Sources.Word (Order, I) = Source;
         end loop;
         if not Listed then
            return No_Keys;
         end if;

         declare
            Index : constant Natural := Directory.Find_Entry (Source);
            Entry_Dir : Directory_Clients.Directory_Client;
            Keys_Dir  : Directory_Clients.Directory_Client;
         begin
            if Index = 0
              or else Directory.Entry_File_Kind (Index)
                        /= Directories.Directory
            then
               return No_Keys;
            end if;
            declare
               Found : Directories.Directory_Object'Class :=
                 Directory.Get_Directory (Index);
            begin
               Entry_Dir.Open (Found.Directory_Cap);
            end;

            declare
               Keys_Index : constant Natural :=
                 Entry_Dir.Find_Entry ("keys");
            begin
               if Keys_Index = 0
                 or else Entry_Dir.Entry_File_Kind (Keys_Index)
                           /= Directories.Directory
               then
                  Entry_Dir.Close;
                  return No_Keys;
               end if;
               declare
                  Found : Directories.Directory_Object'Class :=
                    Entry_Dir.Get_Directory (Keys_Index);
               begin
                  Keys_Dir.Open (Found.Directory_Cap);
               end;
               Entry_Dir.Close;
            end;

            declare
               Count  : constant Natural := Keys_Dir.Entry_Count;
               Result : Signatures.Trusted_Key_Array (1 .. Count);
               Last   : Natural := 0;
            begin
               for I in 1 .. Count loop
                  if Keys_Dir.Entry_File_Kind (I)
                    = Directories.Ordinary_File
                  then
                     declare
                        Text : constant String :=
                          Leaf (Read_Text (Keys_Dir, Keys_Dir.Entry_Name (I)));
                     begin
                        if Sources.Check_Key (Text) = Sources.Valid_Key then
                           Last := Last + 1;
                           Result (Last) :=
                             (Point  => Sources.Key_Point (Text),
                              Use_As => Use_Of (Sources.Key_Use (Text)));
                        end if;
                     end;
                  end if;
               end loop;
               Keys_Dir.Close;
               return Result (1 .. Last);
            end;
         end;
      end Keys_Of;

      ------------
      -- Use_Of --
      ------------

      function Use_Of (Text : String) return Signatures.Key_Use is
      begin
         if Text = "release" then
            return Signatures.Release_Key;
         elsif Text = "nightly" then
            return Signatures.Nightly_Key;
         else
            return Signatures.Test_Key;
         end if;
      end Use_Of;

      Root : Directory_Clients.Directory_Client;

   begin
      Open_Library (Root);
      return Below (Root, Sources_Path);
   end Source_Keys;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Table_Names --
   -----------------

   function Table_Names (Layer : Layer_Object) return String_Vectors.Vector is
      Result : String_Vectors.Vector;

      procedure Add (Name : String);
      --  Add Name to Result, if it hasn't it.

      procedure Add_Found
        (Name   : String;
         Number : Natural;
         P, C   : Positive);
      --  Add Name, if Resolve finds command C of package P of the layer
      --  Number by it, or else Name with the package's major, if Resolve
      --  finds the command by that.

      procedure Add_Layer (Number : Natural);
      --  Add the names of the commands of the layer Number.

      ---------
      -- Add --
      ---------

      procedure Add (Name : String) is
      begin
         if not Result.Contains (To_Unbounded_String (Name)) then
            Result.Append (To_Unbounded_String (Name));
         end if;
      end Add;

      ---------------
      -- Add_Found --
      ---------------

      procedure Add_Found
        (Name   : String;
         Number : Natural;
         P, C   : Positive)
      is
         Table      : Package_Vectors.Vector renames Layer_Of (Number).Table;
         With_Major : constant String :=
           Name & "@" & To_String (Table (P).Major);
         Owner, Found_P, Found_C : Natural;
      begin
         Resolve (Layer, Name, Owner, Found_P, Found_C);
         if Owner = Number and then Found_P = P and then Found_C = C then
            Add (Name);
            return;
         end if;
         Resolve (Layer, With_Major, Owner, Found_P, Found_C);
         if Owner = Number and then Found_P = P and then Found_C = C then
            Add (With_Major);
         end if;
      end Add_Found;

      ---------------
      -- Add_Layer --
      ---------------

      procedure Add_Layer (Number : Natural) is
         Table : Package_Vectors.Vector renames Layer_Of (Number).Table;
      begin
         for P in 1 .. Table.Last_Index loop
            for C in 1 .. Table (P).Commands.Last_Index loop
               declare
                  Name : constant String :=
                    To_String (Table (P).Commands (C).Name);
                  Full : constant String :=
                    Ada.Characters.Handling.To_Lower
                      (To_String (Table (P).Name))
                    & "." & Name;
               begin
                  Add_Found (Full, Number, P, C);
                  if not Registry_Has (Name) then
                     Add_Found (Name, Number, P, C);
                  end if;
               end;
            end loop;
         end loop;
      end Add_Layer;

   begin
      Add_Layer (0);
      if not Is_System (Layer) then
         Add_Layer (Layer.Number);
      end if;

      String_Sorting.Sort (Result);
      return Result;
   end Table_Names;

   ------------
   -- Unhold --
   ------------

   overriding procedure Unhold
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
   is
      Index : constant Natural := Find_Package (Item, Name, Major);
   begin
      if Index = 0 then
         raise Constraint_Error
           with "packages: no package " & Name & " in major " & Major;
      end if;
      Item.Table (Index).Held := False;
   end Unhold;

   ------------
   -- Update --
   ------------

   overriding procedure Update
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
      Ignored : constant Maintenance.Offer_Result :=
        Install_Archive (Item, Archive, Updating);
      pragma Unreferenced (Ignored);
   begin
      null;
   end Update;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Maintenance_Server.Identifier_Of (Context, The_System'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream, Restorables.Identifier_Of (Context, The_Restorable'Access));
      Write_Table (Stream, Named, The_System, "");

      Natural'Write (Stream, Natural (Folders.Length));
      for F in 1 .. Folders.Last_Index loop
         String'Output (Stream, To_String (Folders (F).Path));
         Boolean'Write (Stream, Folders (F).Made);
         Named.Add ("folder." & Image (F), Folders (F).Link);
      end loop;

      Natural'Write (Stream, Natural (Index_Records.Length));
      for Item of Index_Records loop
         String'Output (Stream, To_String (Item.Source));
         String'Output (Stream, To_String (Item.Series));
         String'Output (Stream, To_String (Item.Target));
         String'Output (Stream, To_String (Item.Text));
      end loop;

      Rose.Objects.Capability_Identifier'Write
        (Stream, Layers_Server.Identifier_Of (Context, The_Layers'Access));
      Natural'Write (Stream, Natural (Users.Length));
      for Layer of Users loop
         declare
            Prefix : constant String := "u" & Image (Layer.Number) & ".";
         begin
            Natural'Write (Stream, Layer.Number);
            String'Output (Stream, To_String (Layer.User));
            Rose.Objects.Capability_Identifier'Write
              (Stream, Maintenance_Server.Identifier_Of (Context, Layer));
            Boolean'Write (Stream, Layer.Made);
            Named.Add
              (Prefix & "home", Layer.Home.Kinded_Writable_Directory_Cap);
            Named.Add (Prefix & "bank", Layer.Bank);
            if Layer.Made then
               Named.Add
                 (Prefix & "archives",
                  Layer.Archives.Kinded_Writable_Directory_Cap);
            end if;
            Write_Table (Stream, Named, Layer.all, Prefix);
         end;
      end loop;
   end Write_State;

   -----------------
   -- Write_Table --
   -----------------

   procedure Write_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps;
      Layer  : Layer_Object;
      Prefix : String)
   is
      Pending : Pending_Record renames Layer.Pending;
   begin
      Natural'Write (Stream, Natural (Layer.Table.Length));

      for P in 1 .. Layer.Table.Last_Index loop
         declare
            Item           : Package_Record renames Layer.Table (P);
            Package_Prefix : constant String := Prefix & Image (P);
         begin
            String'Output (Stream, To_String (Item.Name));
            String'Output (Stream, To_String (Item.Major));
            String'Output (Stream, To_String (Item.Version));
            Rose.Crypto.SHA_256.Digest'Write (Stream, Item.Key_Id);
            Boolean'Write
              (Stream, Item.Library /= Rose.Capabilities.Null_Capability);
            if Item.Library /= Rose.Capabilities.Null_Capability then
               Named.Add (Package_Prefix & ".library", Item.Library);
            end if;
            Natural'Write (Stream, Natural (Item.Commands.Length));
            for C in 1 .. Item.Commands.Last_Index loop
               String'Output (Stream, To_String (Item.Commands (C).Name));
               Named.Add
                 (Package_Prefix & ".command." & Image (C),
                  Item.Commands (C).Launch);
            end loop;
            Natural'Write (Stream, Natural (Item.Needs.Length));
            for Need of Item.Needs loop
               String'Output (Stream, To_String (Need.Name));
               String'Output (Stream, To_String (Need.Major));
               String'Output (Stream, To_String (Need.Version));
            end loop;
            Boolean'Write (Stream, Item.Held);
            String'Output (Stream, To_String (Item.Previous));
         end;
      end loop;

      Boolean'Write (Stream, Pending.Active);
      if Pending.Active then
         String'Output (Stream, To_String (Pending.Name));
         String'Output (Stream, To_String (Pending.Major));
         String'Output (Stream, To_String (Pending.Archive));
         Natural'Write (Stream, Natural (Pending.Names.Length));
         for Name of Pending.Names loop
            String'Output (Stream, To_String (Name));
         end loop;
         String'Output (Stream, To_String (Pending.Version));
         Natural'Write (Stream, Natural (Pending.Replaced.Length));
         for Name of Pending.Replaced loop
            String'Output (Stream, To_String (Name));
         end loop;
      end if;
   end Write_Table;

end Packages_Server;
