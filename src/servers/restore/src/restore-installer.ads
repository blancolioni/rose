with Rose.Interfaces.Files.File_System.Client;

package Restore.Installer is

   Max_List_Size : constant := 64 * 1024;
   --  The biggest install list (#1100) that restore-install reads, in
   --  bytes. A program's line is about 50 bytes. check-install-list reads
   --  this, and fails the build when the list is bigger (#1810).

   type Install_Action is (Launch, Save, Copy, Install);
   --  Copy is for a file of the library (ADR 0050), which init copies
   --  to the same path in the library directory. Its only flags are
   --  Test_Only, for a file that only a test install copies,
   --  Display_Only, for one that a text-only install leaves out, and
   --  Zip_Archive, for a zip archive that init creates as a file of the
   --  zip kind, which is a directory (ADR 0074; #2162). Install is for
   --  a package's archive, NAME.zip in /rose/install/packages, which
   --  init gives the packages server for the system's layer (ADR 0077,
   --  section 8; #2079). It has no flags. Init reads the action's
   --  position, so they keep their order.

   type Install_Flag is
     (Provides_Keyboard_Interface,
      Requires_Keyboard_Interface,
      Provides_Input_Stream,
      Requires_Input_Stream,
      Provides_Console,
      Is_Driver,
      Provides_Clock,
      Requires_Framebuffer,
      Provides_Screen,
      Requires_No_Framebuffer,
      Requires_Screen,
      Provides_Cap_Sets,
      Requires_Console,
      Test_Only,
      Requires_Input_Controller,
      Provides_Surface_Console,
      Provides_Network_Device,
      Requires_Network_Device,
      Provides_Network,
      Requires_Network,
      Provides_Resolver,
      Is_Command,
      Display_Only,
      Provides_USB,
      Requires_USB,
      Provides_Input_Sources,
      Requires_Input_Sources,
      Provides_Block_Devices,
      Requires_Block_Devices,
      Provides_Random,
      Zip_Archive,
      Requires_Entropy);
   --  Provides_Console: the program is the persistent console, a
   --  Terminal, whose Writer init gives everything installed after
   --  it as standard output (#454). With Provides_Input_Stream as well,
   --  its Reader is standard input.
   --  Is_Driver: the program is from the drivers directory, so init may
   --  give it more caps than other programs (#115).  Install sets it.
   --  Provides_Clock: the program is the clock (ADR 0020), a Clock_Admin
   --  whose ancestor, Clock, init gets, and its third result, Clock_Sync,
   --  which init gives to ntp (ADR 0072, section 3; #1884). Is_Driver
   --  stays where it is in the flag word, because init reads that bit.
   --  Requires_Framebuffer: init installs the program only if the boot
   --  loader gave a framebuffer, and otherwise replies with no caps; init
   --  reads this bit too. Provides_Screen: the program is the screen
   --  driver, whose surface init gets (#582). Requires_No_Framebuffer:
   --  init installs the program only if there is no framebuffer, as for
   --  vga-console; init reads this bit too. Requires_Screen: the program
   --  is given the screen driver's surface after its own caps, as the
   --  console on the surface is (#653). A program has at most one of
   --  Requires_Keyboard_Interface and Requires_Screen.
   --  Provides_Cap_Sets: the program is the userland cap set server
   --  (#825), whose Constructor init gets. Requires_Console: the program
   --  is given the persistent console's Writer after its own caps, in
   --  place of the keyboard or the surface, so that it can write to the
   --  console; it has neither of the other two.
   --  Test_Only: the program is only for the tests, and is installed, or
   --  updated, only by a test install, with self-tests on the kernel's
   --  command line (#1009). It comes after init's bits, so they don't
   --  move.
   --  Requires_Input_Controller: the program is given the
   --  Input_Controller of the last program installed with
   --  Provides_Keyboard_Interface after its own caps, the keyboard and
   --  the mouse in one cap, as the screen driver is (#588). ps2 provides
   --  it, then input, which requires ps2's (#1777); the others that read
   --  the keyboard are given its Event_Source ancestor. A program has at most
   --  one of the Requires_ flags that give a cap.
   --  In the install list, /rose/install/list (#1100), a flag is named
   --  by its name in lower case, apart from Is_Driver, which the
   --  category sets. scripts/check-install-list reads the names from
   --  here.

   --  Provides_Surface_Console: with Provides_Console, the console
   --  publishes Surface_Console, whose ancestor is the Terminal (#655).
   --  It comes after init's bits, so it doesn't move. The console finds
   --  the display server by name (#2080), so no flag marks it.

   --  Provides_Network_Device: the program is a network card's process,
   --  such as virtio_net, which publishes Devices.Network_Device with or
   --  without a card, with a MAC address of 0 without one (#296).
   --  Requires_Network_Device: the program is net, which is given the
   --  first of those Network_Devices that has an address, or the last if
   --  none has (#1760), and then the console's Writer
   --  after its own caps: the only program given two. Provides_Network:
   --  the program is net, which publishes Network.Stack, and whose
   --  Remote_Hosts and Status init gets (#297). Requires_Network: the
   --  program is given net's Remote_Hosts and Status after its own caps,
   --  as dns is. Provides_Resolver: the program is dns, which publishes
   --  Network.Resolver, which init gets (#300).

   --  Is_Command: with the action launch, the program is a command, which
   --  the install launches with Launch_Command and a launch call that
   --  gives it the cap set server's Constructor as Caps.Cap_Set_Service.
   --  Its first result is the interface that a Provides_ flag names,
   --  in place of the one that it publishes. The update boot installs it
   --  again, so that a replaceable one is replaced with its new version
   --  (#1094). It must come after the cap set server in the list.

   --  Display_Only: the program or library file is only for the display
   --  server and the programs that draw on it, and a text-only install,
   --  with text-only on the kernel's command line, leaves it out (#1941).
   --  An update leaves it out of a system that has no trellis in its
   --  command registry, which is a text-only one. A line with Test_Only
   --  as well is installed only by a test install that isn't text-only.
   --  It comes after init's bits, so they don't move.

   --  Provides_USB: the program is usb, which publishes
   --  Devices.USB_Registry (ADR 0070, section 1, #2012). Requires_USB:
   --  the program is a USB controller process or a class process, which
   --  is given the console's Writer and then usb's USB_Registry after
   --  its own caps. It must come after usb in the list, and is the only
   --  Requires_ flag that gives a cap on its line. Both come after
   --  init's bits, so they don't move.

   --  Provides_Input_Sources: the program is input, a command whose
   --  second result is its Devices.Input_Sources (ADR 0070, section 7,
   --  #1779). Requires_Input_Sources: the program is a command, usb-hid,
   --  whose launch call gives it that Input_Sources as its role
   --  Devices.Input_Sources_Service, since its install caps, the console and
   --  usb's registry (Requires_USB), fill the message. It must come after
   --  input in the list. Both come after init's bits, so they don't move.

   --  Provides_Block_Devices: the program is usb-storage, which publishes
   --  Storage.Block_Devices (#1780). Requires_Block_Devices: the program
   --  is given the console's Writer and then that Block_Devices after its
   --  own caps, as block_probe is. It must come after usb-storage in the
   --  list, and is the only Requires_ flag that gives a cap on its line.
   --  Both come after init's bits, so they don't move.

   --  Provides_Random: the program is random (ADR 0016), a command
   --  whose first result, its Entropy.Random, init gets (#1874). Its
   --  second and third, its Entropy.Sink and Constructor of
   --  Entropy.Source objects, are for the feeds (#1875).
   --  It comes after init's bits, so they don't move.

   --  Zip_Archive: the library file is a zip archive, which init creates
   --  with the zip kind (ADR 0074, #2162), so that the library shows it
   --  as a directory. Only a library file can have it. Init reads its
   --  bit, 2 ** 30, so it stays after Provides_Random.

   --  Requires_Entropy: the program is a command that sees events whose
   --  timing an outsider can't know, a feed of random (ADR 0016,
   --  section 4; #1875). The install makes it an Entropy.Source with
   --  random's Constructor, and gives it as its role
   --  Entropy.Source_Service. It must come after random in the list. It is
   --  bit 31, the last that the word of flags has (#1875).

   --  A command launched by the install is given the clock as its role
   --  Time.Clock_Service, if the clock is installed before it, and
   --  random's Entropy.Random as Entropy.Random_Service and its
   --  Entropy.Sink as Entropy.Sink_Service, if random is (#1874,
   --  #1875). media is
   --  saved, not launched: init launches it after zones, with the clock
   --  and zones's Time.Zones (#2160).

   type Install_Flag_Array is array (Install_Flag) of Boolean;

   procedure Install
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client);
   --  Install the programs that the install list, /rose/install/list
   --  in File_System, names (#1100), in its order, from /rose/install,
   --  give init the library's files (ADR 0050), and the packages'
   --  archives (ADR 0077, section 8; #2079). A line of the list that
   --  can't be read is refused, and the console says why.

   procedure Update
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client);
   --  The update boot (ADR 0031, section 4; #829): install the saved
   --  programs of the install list in File_System again, in
   --  the restored exec, with Exec.Update, and replace their entries in
   --  the restored command registry. The restored processes must be
   --  running. Launched programs are persistent: a launched command
   --  (Is_Command) is installed again, but not added to the registry, so
   --  that it can be replaced below (#1094), and the others are left as
   --  they are. File and directory are installed again too: every directory
   --  process holds their launch caps, which launch the newest version
   --  once the old one is retired (#902). Then each restored server that
   --  implements Replaceable is replaced with the new version of its
   --  program (Restore.Replacing, #830). Last, each package's archive on
   --  the media is offered to the system's layer of the packages server
   --  that took over, which installs a newer version of a major that the
   --  system has, or a new major beside it, and leaves the rest (ADR
   --  0077, section 8; #2088).

end Restore.Installer;
