with Rose.Capabilities;
with Rose.Invocation;

package Init.Library is

   --  The library directory, //library (ADR 0050): what comes with Rose,
   --  copied from the install media by the installer, and read-only to
   --  everyone. Init launches it and each directory below it, so that it
   --  holds the right to make each one's files read-only, and links each
   --  into the one above it. The library itself is linked into the
   --  system directory, as library, by Init.Users.Create_System_Directory.

   procedure Set_Kinds (Kinds : Rose.Capabilities.Capability);
   --  Kinds, the kind table (ADR 0047, section 1), is given to every
   --  directory launched from now on, so that the library can hold a
   --  file of a kind, a zip archive (ADR 0074; #2162). Init starts kinds
   --  before the install copies the first library file, so that every
   --  library directory has it. It stays init's.

   procedure Set_Clock (Clock : Rose.Capabilities.Capability);
   --  Clock, the clock's Clock interface (ADR 0020), is given to every
   --  directory launched from now on, for its times and its entries'
   --  (ADR 0053, section 4). Until it is set, a directory has no clock,
   --  and its times are 0. The clock is installed before the file and
   --  directory programs are, so it is set before the first launch.

   procedure Launch_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Linking         : out Rose.Capabilities.Capability);
   --  Launch a directory as a command, against init's own bank, with the
   --  table of kinds Kinds, or none if it is null (ADR 0047), and the
   --  clock that Set_Clock gave, if it was called. Served is its
   --  Writable_Directory, and Linking its Full_Directory, which init uses
   --  as its Protecting_Directory, the directory command's Served and
   --  Linking results (ADR 0036, sections 7 to 9; #2397). Its Control is
   --  deleted, so the directory isn't replaced by an update. Both are
   --  null if the launch fails.

   Max_Path_Length : constant := 64;
   --  The longest path of a library file, as restore's parser has it.

   function Copy_File
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Message         : Rose.Invocation.Invocation_Record;
      Zip_Archive     : Boolean)
      return Boolean;
   --  Message is restore's install message for a file of the library:
   --  cap 0 is a Reader interface that reads it, word 0 is its size, and
   --  the buffer has its path, the bytes of names separated by '/'. Copy
   --  what the reader reads to the file at the path in the library, a
   --  file of the zip kind if Zip_Archive, which the message's flags say
   --  (#2162), and an ordinary file otherwise, and
   --  make the file read-only, launching the library and the directories
   --  on the path if they aren't there yet. False, and Console, a stream,
   --  says so, if the path is empty or too long, a directory can't be
   --  launched, the file can't be created, as a zip archive if it is
   --  one, or what was read isn't the
   --  size. Init's cap to the reader is deleted. This is a function, and
   --  init's Run keeps nothing for it, because Run's stack is bounded.

   function Library_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  The library's Writable_Directory, which is launched now, empty, if
   --  no file has been copied, or null, which Console says, if it can't be
   --  launched.

   function Library_Linking
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  A new cap on the library's Linking_Directory, narrowed from the
   --  Protecting_Directory that init keeps, for the packages server,
   --  which links each package's library into it (ADR 0077, section 2;
   --  #2193). It can't make a file read-only, but it can delete any entry
   --  of the library. The library is launched now, as Library_Directory
   --  does, if it isn't yet. Null if it can't be launched or narrowed.

   Display_Settings_Path : constant String := "display/settings";
   --  The display's default settings in the library (ADR 0051, section
   --  4).

   procedure Give_Display_Settings
     (Surface_Console : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability);
   --  Give Surface_Console, the console's published interface, the
   --  directory at Display_Settings_Path in the library, as a Tree, which
   --  can't change it. Nothing happens if Surface_Console is null, as it
   --  is for the VGA console. If the library has no such directory,
   --  because the install copied no settings, Console, a stream, says so,
   --  and the display server draws its weave.

   function Package_Directory
     (Path : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of the library's directory
   --  Path, a package's, as language/raven, for a library role (ADR
   --  0062), or the null cap if the library has no such directory. The
   --  library is read-only all the way down to whoever gets the cap (ADR
   --  0050, section 3), as the Directory interface has no way to change
   --  it.

   function Writable_Package_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String)
      return Rose.Capabilities.Capability;
   --  The Writable_Directory of the library's directory Path, which is
   --  launched, empty, with the directories above it, if it isn't there,
   --  or the null cap if it can't be. The cap stays init's: a caller
   --  sends it and doesn't delete it. Init gives zones rose/core/settings
   --  this way, for the system's zone (ADR 0079, section 8; #2161), and
   --  ntp, for the administrator's list of time servers (ADR 0072,
   --  section 5; #1885); nothing else that it launches gets a writable
   --  library directory.

   procedure Give_Folders
     (Admin   : Rose.Capabilities.Capability;
      Console : Rose.Capabilities.Capability);
   --  Give the packages server, through Admin, its Packages.Library_Admin,
   --  the Linking_Directory of each directory below the library that init
   --  has launched, with its path, so that it can link packages' libraries
   --  into them, such as rose/core/package-test (ADR 0077, section 9;
   --  #2397). A directory gives its Linking_Directory only to whoever
   --  launched it, and the packages server makes the folders that it
   --  needs below these. Init gives them once, when it starts the packages
   --  server, after the install has copied the library: the packages come
   --  last in the install's list. Admin stays the caller's. A refusal is
   --  written to Console.

   procedure Give_System_Directory
     (Surface_Console : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability);
   --  Give Surface_Console, the console's published interface, System,
   --  the system directory's Fixed_Directory, from whose library entry the
   --  console binds the display server's library roles (ADR 0062, #1523).
   --  Nothing happens if either is null. System stays init's.

   procedure Give_Commands
     (Surface_Console : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability);
   --  Give Surface_Console, the console's published interface, Commands,
   --  the registry's Commands interface, in which the console finds the
   --  display server by name each time it launches it (#2080). Nothing
   --  happens if either is null. Commands stays init's. A failure is
   --  written to Console.

end Init.Library;
