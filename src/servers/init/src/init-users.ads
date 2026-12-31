with Rose.Capabilities;
with Rose.Words;

package Init.Users is

   --  Users are created and checked by the auth server (#455), and what
   --  they may have is decided by the rights broker (ADR 0021).

   Mode_None    : constant Rose.Words.Word := 0;
   Mode_Elevate : constant Rose.Words.Word := 1;
   Mode_Granted : constant Rose.Words.Word := 2;
   --  The modes of Rights_Admin.Allow.

   procedure Start_Kinds
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Table           : out Rose.Capabilities.Capability);
   --  Launch the kinds command, add the kinds of file to its table, and
   --  return the table's Kind_Table interface (ADR 0047, section 1;
   --  #1157), or the null cap if any of it fails. The one kind is the
   --  record file, Records.Sequence, which the records command serves.
   --  Init keeps neither the right to add kinds nor kinds's Replaceable,
   --  but keeps the table's Viewing_Kind_Table interface (ADR 0074,
   --  section 9) for Start_Supervisor, which gives it to the supervisor
   --  for petal.

   procedure Start_Http
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Http            : out Rose.Capabilities.Capability);
   --  Launch the http command, with the launch interface of http_reader,
   --  Random and Clock, which it gives each transfer for https (#1865),
   --  and return its Network.HTTP (ADR 0057, section 3; #1382), or the
   --  null cap if it can't be launched. Init gives it out for the public
   --  HTTP_Service role. It needs nothing from the network: each scheme
   --  is made with its holder's own Remote_Hosts and Resolver. Cap_Sets
   --  is the cap set server's Constructor, its Cap_Set_Service role, with
   --  which an update can replace it (#1094).

   procedure Start_Zones
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Settings        : Rose.Capabilities.Capability;
      Zones           : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability);
   --  Launch the zones command, with the library, read-only, and
   --  Settings, the Writable_Directory of the library's
   --  rose/core/settings, and return its Time.Zones (ADR 0079, section 4;
   --  #2156) and its Time.Zones_Admin, which sets the system's zone
   --  (section 8; #2161), or null caps if it can't be launched. Init
   --  gives Zones to the self tests, and later to the programs that have
   --  the public Time.Zones_Service role (#2158), and Admin to the rights
   --  broker and to Ask_Zone. Cap_Sets is the cap set server's
   --  Constructor, its Cap_Set_Service role, with which an update can
   --  replace it. Settings stays init's.

   procedure Start_Media
     (Find_Cap : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Root     : out Rose.Capabilities.Capability);
   --  Launch the media command, which serves the USB sticks' file
   --  systems (ADR 0078), with Clock, the clock's Clock, for its
   --  Time.Clock_Service role, and Zones, zones's Time.Zones, for its
   --  Time.Zones_Service role, in whose system zone it reads the sticks'
   --  times (ADR 0079, section 7; #2160). Either can be null. Return its
   --  root directory, which init links into the system directory as
   --  media, or the null cap if it can't be launched. Its console and
   --  usb-storage's Block_Devices are its install caps.

   procedure Start_NTP
     (Find_Cap   : Rose.Capabilities.Capability;
      Cap_Sets   : Rose.Capabilities.Capability;
      Random     : Rose.Capabilities.Capability;
      Hosts      : Rose.Capabilities.Capability;
      Status     : Rose.Capabilities.Capability;
      Resolver   : Rose.Capabilities.Capability;
      Clock_Sync : Rose.Capabilities.Capability;
      Settings   : Rose.Capabilities.Capability;
      Admin      : out Rose.Capabilities.Capability);
   --  Launch ntp, the NTP client (ADR 0072, #1884), with the roles that
   --  src/drivers/ntp/rose-core-ntp.idl declares: Cap_Sets, the cap set
   --  server's Constructor, for its handover; Random, random's
   --  Entropy.Random; Hosts and Status, net's Remote_Hosts and Status;
   --  Resolver, dns's; and Clock_Sync, the clock's, which no one else is
   --  given (ADR 0072, section 3). Its argument Library is the library's
   --  rose/core directory, read-only, whose ntp-servers file is the
   --  default list, and Settings, which stays the caller's, the library's
   --  rose/core/settings, writable, where it keeps the administrator's
   --  list (#1885). Admin is its Time.Time_Servers_Admin, which sets that
   --  list, or the null cap if a cap is missing, or ntp can't be
   --  launched. Its Replaceable result is deleted, as an update finds it
   --  for itself.

   function Find_Commands
     (Registry : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Where commands are found by name for the lock, the supervisor and
   --  the sessions, and the console on a surface: the packages server's
   --  Commands.Lookup view of the system's layer, which looks a name up
   --  in Registry, the base system's registry, first (ADR 0077, section
   --  2; #2078), or Registry itself if packages didn't start. The cap is
   --  init's; the caller doesn't delete it.

   procedure Start_Packages
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Exec            : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Archives        : out Rose.Capabilities.Capability;
      Packages        : out Rose.Capabilities.Capability;
      Library_Admin   : out Rose.Capabilities.Capability);
   --  Launch a directory for the packages server's archives, with Kinds,
   --  the table of kinds, since each archive is a file of the zip kind,
   --  and the packages command, against a bank of its own below the
   --  system bank, with a limit (ADR 0077, section 2; #2192, #2193). It
   --  is given Exec, exec's Processes.Exec, Commands, the registry's
   --  Commands.Lookup, the directory, and Library, the library's
   --  Linking_Directory, into which it links each package's library.
   --  Library stays init's. Return the directory's Writable_Directory,
   --  Archives,
   --  which Create_System_Directory links in as packages, and the
   --  system's Packages.Maintenance, Packages, which init gives the
   --  rights broker, and its Packages.Library_Admin, Library_Admin, with
   --  which init gives it the library's folders that it made, and then
   --  deletes (#2397). All three are null if anything fails. Cap_Sets is
   --  the cap
   --  set server's Constructor, its Cap_Set_Service role, with which an
   --  update can replace it. It keeps the layer's Commands.Lookup and
   --  Packages.Installed views for Find_Commands and Start_Supervisor
   --  (#2078), and the server's Packages.User_Layers, which
   --  Package_Layers gives (#2083).

   function Package_Layers return Rose.Capabilities.Capability;
   --  The packages server's Packages.User_Layers, which gives each
   --  user's own packages (ADR 0077, section 3; #2083), or null if
   --  packages didn't start. The cap is init's; the caller doesn't
   --  delete it.

   procedure Start_Observe
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Mem_Observer    : Rose.Capabilities.Capability;
      Store_Observer  : Rose.Capabilities.Capability;
      Log_Observer    : Rose.Capabilities.Capability;
      Statistics      : out Rose.Capabilities.Capability;
      Observing       : out Rose.Capabilities.Capability);
   --  Launch the observe command, with the kernel's Process_Readings and
   --  Process_Caps caps and Mem_Observer, Store_Observer and
   --  Log_Observer, the read-only interfaces of mem, the store and the
   --  log server, and return its
   --  System_Statistics and Observing (ADR 0054, sections 1 and 6; #198,
   --  #1266), or null caps if it can't be launched. Init holds those four
   --  for observe alone, and gives Statistics out for the public
   --  System_Statistics_Service role. Observing gives an observer only
   --  for a bank's Observer_Token. Cap_Sets is the cap set server's
   --  Constructor, its Cap_Set_Service role, with which an update can
   --  replace it (#1094).

   procedure Start_Auth
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Auth            : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Launch auth as a command, and return its Auth, Auth_Admin and
   --  Replaceable interfaces (#831), or null caps if the launch fails.
   --  Cap_Sets is the cap set server's Constructor, its Cap_Set_Service,
   --  Clock the clock (ADR 0020), and Kinds the table of kinds, which auth
   --  gives each home directory (ADR 0053, ADR 0047), or the null cap.

   procedure Create_System_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Media           : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      System          : out Rose.Capabilities.Capability);
   --  Launch a directory for the system directory, with the table of
   --  kinds Kinds, or none if it is null, launch the null stream, and add
   --  it to the directory as null (ADR 0035, sections 1 and 4), with
   --  Clock, for the null directory's times (ADR 0053). Link in
   --  Library, the library's Writable_Directory, as library, unless it is
   --  null (ADR 0050), Media, media's root directory, as media,
   --  read-only, unless it is null (ADR 0078, section 2), and Packages,
   --  the Writable_Directory where the packages server keeps its
   --  archives, as packages, unless it is null (ADR 0077, section 2).
   --  Everyone reads library and packages through the system directory.
   --  System is the directory's Fixed_Directory interface (ADR 0036,
   --  section 3), or the null cap if anything fails.

   Max_Name_Length     : constant := 64;
   Max_Password_Length : constant := 128;

   procedure Ask_First_User
     (Console       : Rose.Capabilities.Capability;
      Output        : Rose.Capabilities.Capability;
      Name          : out String;
      Name_Last     : out Natural;
      Password      : out String;
      Password_Last : out Natural);
   --  Name is Max_Name_Length characters, and Password
   --  Max_Password_Length, both from 1.
   --
   --  Ask the person installing for the first user's name and password
   --  (#456), on Console, the console's Terminal interface, writing the
   --  questions to Output, its stream. The name is asked for until it is
   --  from 1 to Max_Name_Length letters, digits, '_', '-' or '.'. The
   --  password is read with echo off, and then again, until the two are
   --  the same and not empty.

   procedure Ask_Zone
     (Console : Rose.Capabilities.Capability;
      Output  : Rose.Capabilities.Capability;
      Zones   : Rose.Capabilities.Capability;
      Admin   : Rose.Capabilities.Capability);
   --  Ask the person installing for the system's zone (ADR 0079, section
   --  8; #2161), on Console, the console's Terminal interface, writing
   --  the question to Output, its stream. A name that Zones, zones's
   --  Time.Zones, doesn't have is asked for again, and the zone is set
   --  with Admin, its Time.Zones_Admin. An empty line sets nothing, and
   --  the system's zone stays UTC. Admin is deleted, and Zones stays
   --  init's. Nothing is asked if Console, Zones or Admin is null.

   procedure Wait_For_Enter
     (Console : Rose.Capabilities.Capability;
      Output  : Rose.Capabilities.Capability;
      Message : String);
   --  Write Message to Output, and wait for a line from Console, the
   --  console's Terminal interface.

   procedure Create_First_User
     (Name     : String;
      Password : String;
      Admin    : Rose.Capabilities.Capability;
      User     : out Rose.Capabilities.Capability;
      Home     : out Rose.Capabilities.Capability);
   --  Create the first user through Admin, an Auth_Admin interface, and
   --  give the user a .petalrc. User and Home are null if it fails.

   function Check_Login
     (Auth     : Rose.Capabilities.Capability;
      Name     : String;
      Password : String)
      return Boolean;
   --  True if Auth.Login gives a user for Name and Password.

   function Start_Supervisor
     (Find_Cap        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Rights          : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability;
      Hosts           : Rose.Capabilities.Capability;
      Status          : Rose.Capabilities.Capability;
      Resolver        : Rose.Capabilities.Capability;
      Http            : Rose.Capabilities.Capability;
      Statistics      : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability;
      Zones           : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Sink            : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      Sessions        : Rose.Capabilities.Capability;
      Lock            : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the console supervisor as a command (#526). It completes its
   --  launch call with its Supervisor interface, Control, and launches
   --  login once it is restored, or once Control's Start is called.
   --  Sessions is the console's Session_Console, which opens windows for
   --  a session (#586), or null. Lock is the lock process's
   --  Session_Lock, which the supervisor tells each session's user
   --  (#507), or null. Hosts and Status are net's Remote_Hosts
   --  and Status, which petal binds network words and roles with
   --  (#1188), Resolver is dns's, which it looks names up with (#300),
   --  and Http is http's Network.HTTP, which it makes its http scheme
   --  with (#1382): each is null if there is no network. Statistics is
   --  observe's System_Statistics, which petal gives to commands with
   --  the System_Statistics_Service role (ADR 0054, section 6; #198), and
   --  Observing is observe's Observing, which petal gets an observer of
   --  its own bank from for commands with the Session_Observer_Service
   --  role (section 2): each is null if observe isn't running. It is
   --  also given kinds's Viewing_Kind_Table, which Start_Kinds kept, and
   --  which petal launches a kind's viewer from (ADR 0074, section 9),
   --  or null if there is none. Zones is zones's Time.Zones, which petal
   --  gets the user's zone from (ADR 0079, section 5; #2158), or null.
   --  Random is the random driver's Entropy.Random, which petal gives
   --  the Entropy.Random_Service role (ADR 0016; #1874), or null. Sink
   --  is its Entropy.Sink, for the Entropy.Sink_Service role (#1875), or
   --  null.
   --  It finds commands with Find_Commands (Commands), and is given the
   --  packages server's Packages.Installed view, which Start_Packages
   --  kept, for petal's Packages.Installed_Service role, or null if
   --  packages didn't start (ADR 0077, section 2; #2078).
   --  False if it can't be launched.

   function Start_Lock
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Console_Lock    : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the lock process as a command (ADR 0018, #507), with the
   --  console's Console_Lock, and the system directory, from whose library
   --  it binds login's library roles (ADR 0062, ADR 0067). It completes
   --  its launch call with its Session_Lock interface, Control, for the
   --  supervisor. From then on the console locks at every restore, and
   --  the lock unlocks it. False if it can't be launched.

   procedure Start_Console (Control : Rose.Capabilities.Capability);
   --  Call Start on the supervisor whose Supervisor interface is
   --  Control, for an install that doesn't restart.

   function Root_Observer
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  An observer of the root bank, which sees every process, from
   --  Observing, observe's Observing, and the root bank's token, from
   --  Storage, the store's Store, or the null cap if observe or the store
   --  doesn't give one. Storage and Observing stay init's; the observer is
   --  the caller's.

   function Root_Tracer
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  A tracer of the root bank, which sets every process's trace flags
   --  (ADR 0083, section 2), as Root_Observer gives an observer.

   procedure Start_Rights
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Clock_Admin     : Rose.Capabilities.Capability;
      Storage         : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability;
      Local_Ports     : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Zones_Admin     : Rose.Capabilities.Capability;
      Servers_Admin   : Rose.Capabilities.Capability;
      Rights          : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability);
   --  Launch rights, the rights broker (ADR 0021), as a command, and
   --  return its Rights and Rights_Admin interfaces, or null caps if the
   --  launch fails. Console is its standard output, and Clock_Admin the
   --  clock's Clock_Admin interface, which it holds as its
   --  Clock_Admin_Service role. Storage is the store's interface and
   --  Observing observe's: the broker holds an observer of the root bank
   --  as its System_Observer_Service role (ADR 0054, section 2), and a
   --  tracer of it as its System_Tracer_Service role (ADR 0083, section
   --  2), or null caps if observe isn't running. Local_Ports is net's,
   --  which it holds as its Local_Ports_Service role (#1441), or the null
   --  cap if net isn't running. Packages is the system's Packages.Maintenance,
   --  which it holds as its System_Packages_Service role (ADR 0077,
   --  section 2; #2192), or the null cap if packages isn't running.
   --  Zones_Admin is zones's, which it holds as its Zones_Admin_Service
   --  role (ADR 0079, section 8; #2161), or the null cap if zones isn't
   --  running. Servers_Admin is ntp's Time.Time_Servers_Admin, which it
   --  holds as its Time_Servers_Admin_Service role (ADR 0072, section 5;
   --  #1885), or the null cap if ntp isn't running. They are the caps of
   --  its roles, as
   --  src/utilities/rights/rose-core-rights.idl declares them.

   function Allow
     (Admin    : Rose.Capabilities.Capability;
      User     : String;
      Category : String;
      Mode     : Rose.Words.Word)
      return Boolean;
   --  Set how User may get Category, through Admin, a Rights_Admin
   --  interface. "*" is every category. True if the broker set it.

   function Check_Rights
     (Rights : Rose.Capabilities.Capability;
      User   : Rose.Capabilities.Capability;
      Role   : String)
      return Boolean;
   --  True if the broker, through Rights, a Rights interface, refuses the
   --  role Role to User, a User interface, in an ordinary request, and
   --  grants it under sudo, as a policy of elevate does. The grant is
   --  finished again.

end Init.Users;
