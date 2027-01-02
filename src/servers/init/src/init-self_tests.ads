with Rose.Capabilities;
with Rose.Words;

package Init.Self_Tests is

   function Run
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Screen          : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Remote_Hosts    : Rose.Capabilities.Capability;
      Network_Status  : Rose.Capabilities.Capability;
      Resolver        : Rose.Capabilities.Capability;
      Http            : Rose.Capabilities.Capability;
      Leander_Library : Rose.Capabilities.Capability;
      Tests_Library   : Rose.Capabilities.Capability;
      User_Layers     : Rose.Capabilities.Capability)
      return Boolean;
   --  Run the run_self_tests command, found through the command
   --  registry's Find_Cap, and wait for it to finish (#460). It is called
   --  with the caps of its roles (src/utilities/run_self_tests/
   --  rose-core-run_self_tests.idl): Standard_Output, Create_Endpoint,
   --  Commands, the registry's Commands interface, Clock, the clock's
   --  Clock interface, a sub-bank of the system bank (Init.Grants), for
   --  its Storage_Service role,
   --  Screen, the screen driver's surface or the null cap, for its
   --  Screen_Service role (#582), and Create_Signal, the kernel cap that
   --  makes signal caps, for its Create_Signal role (#708), Cap_Sets,
   --  the Create cap of the userland cap set server, for its
   --  Cap_Set_Service role (#825), Replace_Process, mem's Replacer,
   --  for its Replace_Process role (#866), Timer, the timer's Timer
   --  interface, for its Timer_Service role (#1014), and Remote_Hosts and
   --  Network_Status, net's Remote_Hosts and Status, or null caps, for
   --  its Remote_Hosts_Service and Status_Service roles (#297), and
   --  Resolver, dns's Resolver or the null cap, for its
   --  Resolver_Service role (#300), and Http, http's Network.HTTP or the
   --  null cap, for its HTTP_Service role (#1382), and Leander_Library,
   --  the library's language/leander, or the null cap if it has none,
   --  for its library role Language.Leander_Library (ADR 0062, ADR
   --  0065), and Tests_Library, the library of the test install's
   --  package, Rose.Core.Tests (#2336), or the null cap, for its
   --  library role Core.Tests_Library (#1932). Its
   --  argument User_Layers is the packages server's, or the null cap,
   --  for the user layers test (#2083).
   --  True if the command completed, False if it could not be run, or
   --  failed because a test failed.

   function Accounting_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  ADR 0081's accounts (#2365), through init's Account_Service cap:
   --  make an account, read it, charge init to it, launch echo -n,
   --  found through Find_Cap, with nothing to write, and stop. echo is
   --  created while exec and elf serve init's calls, so it is charged to
   --  the account, and mem, serving its faults, calls the store, which
   --  calls ata: the account has cycles, calls and faults, and served
   --  time for at least two endpoints, so for a call that a server made
   --  while it served init, largest first, with mem's Page_Fault among
   --  them.
   --  Then release it, and check that its caps fail. True if every
   --  check passed.

   function Trace_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  ADR 0083's trace flags (#2426), through init's Process_Trace cap:
   --  init has none, takes Calls and Children, reads them back, launches
   --  echo -n, found through Find_Cap, and clears them, which gives the
   --  flags it had. echo is created while exec serves init's call, so it
   --  starts with init's flags, and its calls are in the serial log,
   --  which test-boot checks. Then a bit that isn't a flag, no words, and
   --  a process that doesn't exist are refused. True if every check
   --  passed.

   function Bind_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability)
      return Boolean;
   --  Register endpoints in init, declare an interface's members, and bind
   --  them through its endpoint cap (ADR 0075, #2021): a declared
   --  interface binds, with the null cap for an id that isn't one of its
   --  members; one with no members declared refuses with
   --  Invalid_Operation; declaring an id that init hasn't registered
   --  fails with Invalid_Endpoint and declares nothing; and rescinding
   --  the cap that an interface cap was derived from revokes the caps
   --  bound through it. Binding never calls the server, so init can bind
   --  its own endpoints. It reports each check on Standard_Output, and is
   --  True if they all passed.

   function Derive_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability;
      Delete_Cap      : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability)
      return Boolean;
   --  Derive capabilities from Find_Cap, the registry's, and check what
   --  rescinding one of them does (ADR 0001, #116): the capability goes on
   --  working, and so do its parent and its siblings, but what was
   --  derived from it does not; and that a capability can be derived from
   --  to a depth of eight, and no more.  If Cap_Sets, the Create cap of
   --  the userland cap set server, isn't null, also check that a parent
   --  passed through a cap set survives its holder's copy (ADR 0032,
   --  #864): deleting the holder's copy leaves its child working, and the
   --  copy taken from the set still revokes the child.  Delete_Cap is
   --  the kernel's retired cap, which only init has, and the test checks
   --  that it still deletes (#1023); the rest of the test deletes with
   --  the Delete flag (#1022).  It reports each check on Standard_Output,
   --  and is True if they all passed.

   function DMA_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Grant init two DMA pages (#291), as a device-pages request does,
   --  map them, and check that they hold what is written to them; and
   --  check that a grant that overlaps them for another owner is refused,
   --  and that the kernel refuses a range that runs past the first
   --  megabyte, and one that is RAM. The pages are 16#9C# and 16#9D#,
   --  above init's own image. It reports each check on Standard_Output,
   --  and is True if they all passed.

   function Ports_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Check that ports are claimed for reading and for writing apart
   --  (#2378): one owner can read a port that another writes, but not
   --  one that another reads, nor write one that another writes, and an
   --  owner can have its own ports again. The ports are COM4's, 2E8 and
   --  2E9, which nothing in Rose uses. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function Process_Caps_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Read init's own caps with the Process_Caps cap (ADR 0054, section
   --  3; #1266), a page at a time, and check that the slots come in
   --  order, that the Process_Readings and Process_Caps caps are the
   --  kernel caps they should be, and that a valid endpoint cap has its
   --  endpoint id and server; that a read from a slot starts there; and
   --  that a call with no buffer, and one for a process that isn't there,
   --  are refused. It also walks init's slots with the Next_Slot flag
   --  (#1038), which must give the same slots as the readings, and none
   --  after the last or past the table. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function Process_Readings_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Read the kernel's process table with the Process_Readings cap (ADR
   --  0054), a page at a time, and check that idle and init are there,
   --  that init has invoked caps, and that the ticks charged to the
   --  processes add up to no more than the clock's count; and that a
   --  call with no buffer is refused. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function Observer_Sources_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Mem_Observer    : Rose.Capabilities.Capability;
      Store_Observer  : Rose.Capabilities.Capability;
      Log_Observer    : Rose.Capabilities.Capability)
      return Boolean;
   --  Ask mem's Memory_Observer, the store's Store_Observer and the log
   --  server's Log_Observer (ADR 0054)
   --  about the processes in the first page of the kernel's process
   --  table, and about physical memory and the store, and check that the
   --  answers are plausible: some process has pages mapped, a bank and
   --  page faults, every process with a bank has a parent bank, and the
   --  store has reserved pages and read or written some. Run after the
   --  persistent holders have started, so that launched processes have
   --  banks. It reports each check on Standard_Output, and is True if
   --  they all passed.

   function Observer_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Storage         : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability)
      return Boolean;
   --  Scope (ADR 0054, section 1). Launch a swap_probe, found through
   --  Find_Cap, in a test bank, and make another test bank that holds
   --  nothing. Ask each bank, and Storage's root bank, for its
   --  Observer_Token, and Observing, the observe server's, for an
   --  observer for each. Check that the test bank's observer lists the
   --  probe and nothing else, and is refused a process outside its
   --  scope; that both see the same caps of the probe's, and that only
   --  the root's shows a server outside the test bank (#1266); that the
   --  empty bank's lists nothing; that the root's starts at idle and
   --  lists more; and that a released observer, a made-up token and the
   --  token of a destroyed bank are refused. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function Statistics_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Statistics      : Rose.Capabilities.Capability;
      Checkpointer    : Rose.Capabilities.Capability)
      return Boolean;
   --  Ask Statistics, the observe server's System_Statistics (ADR 0054,
   --  section 6), for each of its totals, and check that they are
   --  plausible and agree with each other: the clock has ticked, idle
   --  has had no more of the ticks than there are, there are processes, no
   --  more ready than there are and no more than the limit, some
   --  physical pages are in use, the root bank has pages, the store has
   --  read or written, and the times only go up. It takes a checkpoint
   --  with Checkpointer, and checks that the pages written grew by at
   --  least the pages that were dirty before it (#1930). It reports each
   --  check on Standard_Output, and is True if they all passed.

   function Zones_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Zones           : Rose.Capabilities.Capability;
      Admin           : Rose.Capabilities.Capability)
      return Boolean;
   --  Ask Zones, zones's Time.Zones (ADR 0079, section 4; #2156), for
   --  Europe/Amsterdam, and check its name, its offset and abbreviation in
   --  winter and in summer of 2026, and that Offset_Until gives the start
   --  of daylight saving. Check that a name that isn't a zone, a name in
   --  the wrong case, a directory and the archive's version file are
   --  refused, and that System_Zone is UTC, since a test install has no
   --  setting. Check that the list of zones is in order, and has
   --  Europe/Amsterdam but not the version file, and that Admin, its
   --  Time.Zones_Admin (section 8; #2161), refuses to set a name that
   --  isn't a zone, and sets UTC, which leaves the system's zone as it
   --  was. Zones and Admin stay init's. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function Swap_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Record_Swapper  : Rose.Capabilities.Capability)
      return Boolean;
   --  The kernel's part of replacing a running process (ADR 0032, #862).
   --  Launch three swap_probe commands, found through Find_Cap, in a test
   --  bank: probes 1 and 2, which answer their numbers, and probe 3,
   --  which asks probe 1 while probe 1's calls are held, so its call
   --  waits. Once probes 1 and 2 both wait to receive, swap them, have
   --  mem swap its records of them through Record_Swapper, release the
   --  calls, and check that probe 2 takes probe 3's call, failing at
   --  once if it doesn't (#2116); that init's caps to probe 1, and a cap
   --  derived from one, reach probe 2; that probe 3's waiting call was
   --  answered by probe 2; and that init's caps to probe 2 are refused.
   --  Destroying the bank ends the probes. It reports each check on
   --  Standard_Output, and is True if they all passed.

   function PCI_Test
     (Bus             : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Check the pci server's interfaces (#292) on the IDE controller that
   --  ata uses, found through Bus, the pci server's PCI_Bus: that it is
   --  found once and only once, that its vendor id reads back, that BAR 4
   --  decodes as 16 I/O ports, that its command register can be written
   --  back unchanged and that a write of any other bit is refused, and
   --  that init grants the device to one owner only, and the ports of its
   --  BAR 4. It reports each check on Standard_Output, and is True if they
   --  all passed.

   function Packages_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Tests           : Rose.Capabilities.Capability;
      Observer        : Rose.Capabilities.Capability;
      Has_Fixture     : Boolean)
      return Boolean;
   --  Check the system's layer of packages, Packages, which the packages
   --  server serves as Packages.Maintenance (ADR 0077, section 2; #2192),
   --  against Commands, the registry's Commands.Lookup: its command names
   --  are the registry's, in the same order, from the same positions; it
   --  finds a base command and refuses a name that the registry doesn't
   --  have; and, while nothing is installed, it lists no package, has no
   --  package's library, and refuses to remove one. Then, from Tests, the
   --  Directory of the test install's package, Rose.Core.Tests (#2193,
   --  #2336): it refuses a
   --  package with a changed entry, one signed by a key it doesn't trust
   --  and one for the other target, and still has nothing installed. If
   --  Has_Fixture, the build lists the boot tests' source fixture among
   --  the system's sources, and it checks the fixture's indexes from
   --  Tests; a nightly or release build lists no test source, so it says
   --  that it skips them (#2390, #2448). It
   --  installs and removes the test package, and then does all of that
   --  again, checking through Observer, an observer of the root bank,
   --  that the packages process holds as many caps after it as before,
   --  so that neither a refused install nor an install and a remove
   --  leaves a cap behind; it releases and deletes Observer. Then
   --  it installs the test package, Rose.Core.Package_Test, lists it,
   --  finds its command by its own name and by its qualified name, lists
   --  the command among the registry's, gives its library, with its
   --  hello.txt, and refuses to install it again. The package stays
   --  installed, for hold_packages to check after a restore. It reports
   --  each check on Standard_Output, and is True if they all passed.

   function Page_Out_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Checkpointer    : Rose.Capabilities.Capability)
      return Boolean;
   --  Mem drops clean pages to keep a reserve of free pages (ADR 0028,
   --  section 5; #973). Launch two page_probe commands, found through
   --  Find_Cap, in a test bank: a filler, given Checkpointer, init's
   --  Take_Checkpoint, and a caller, given the filler's Writer, which
   --  fills a buffer. Take a checkpoint, so the buffer is clean, and ask
   --  the caller's Name, which sends the buffer to the filler. The filler
   --  fills more memory than the machine has, with a checkpoint after
   --  each chunk, and then checks it all and the buffer, whose pages mem
   --  must skip while the call is in progress (#972). Destroying the bank
   --  ends the probes, and their caps with them. Then do it all again in
   --  a new bank, with no checkpoints, so that mem has to page changed
   --  pages out to the log, and ask for checkpoints as its table of
   --  changes fills (#974). It reports each check on Standard_Output, and
   --  is True if they all passed.

   type Forward_Result is
     (Passed, No_Update_Cap, Nothing_From_Restore, Update_Failed,
      No_Test_Bank, Launch_Failed);
   --  The result of Exec_Forward_Test: Passed, or the step that failed.
   --  Exec_Copy_Test gives the first four.

   function Exec_Copy_Test
     (Update_Cap    : Rose.Capabilities.Capability;
      Binary_Stream : Rose.Capabilities.Capability)
      return Forward_Result;
   --  Update the program copy_test from Binary_Stream with Update_Cap,
   --  exec's Update, with no install caps, so that exec compares the
   --  image with the installed version's (#1110). Restore-install sends
   --  five images in turn: the first four pages of replaceable_test,
   --  then twice the same with its last byte changed, which copies the
   --  three matching pages, then twice its first three pages, which
   --  copies them at the end. Each second update is of the image just
   --  installed, which exec finds the same only if it stored it page for
   --  page. Exec says "new version" for each change, which the test
   --  script counts: init can't see whether an image changed. Passed if
   --  the update gave a Launch interface; Binary_Stream and that are
   --  deleted.

   function Exec_Forward_Test
     (Update_Cap    : Rose.Capabilities.Capability;
      Binary_Stream : Rose.Capabilities.Capability;
      Old_Launch    : Rose.Capabilities.Capability;
      Install_Cap   : Rose.Capabilities.Capability)
      return Forward_Result;
   --  Install replaceable_test again from Binary_Stream with Update_Cap,
   --  exec's Update, giving it Install_Cap as an install cap, so that it
   --  is a new version and the old one is retired (#902). Then launch it
   --  as a command through Old_Launch, the first version's Launch
   --  interface, against a test bank, which is then destroyed. Passed
   --  if the launch through the retired version's cap works.

   function Exec_Bank_Test
     (Update_In_Bank_Cap : Rose.Capabilities.Capability;
      Binary_Stream      : Rose.Capabilities.Capability;
      Binary_Length      : Rose.Words.Word;
      Step               : Rose.Words.Word;
      Standard_Output    : Rose.Capabilities.Capability)
      return Boolean;
   --  Step 1 or 2 of the test of exec's Update_In_Bank (#2076), with
   --  replaceable_test's image, Binary_Length bytes, from Binary_Stream.
   --  Step 1 installs it into a test bank with a limit of one page,
   --  which exec must refuse. Step 2 installs it into a test bank with
   --  room, checks that the bank is charged a region, and pages, but no
   --  more than the image has, launches it as a command against another
   --  test bank, destroys the first bank while it runs, and checks that
   --  a launch through its Launch interface then fails. Destroying the
   --  other bank ends the command, and exec then frees the program,
   --  which test-boot checks. It reports a failed check on
   --  Standard_Output, and is True if they all passed.

   Bank_Test_Name : constant String := "exec_bank_test";
   --  The name of the program that Exec_Bank_Test installs.

   function Exec_Retire_Test
     (Update_Cap      : Rose.Capabilities.Capability;
      Retire_Cap      : Rose.Capabilities.Capability;
      Binary_Stream   : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Install replaceable_test from Binary_Stream with Update_Cap, as a
   --  program whose name is longer than 16 characters, and launch it as
   --  a command against a test bank. Retire it by name with Retire_Cap,
   --  exec's Retire, while it runs (#2075), after checking that a name
   --  that differs only after its 16th character retires nothing. Then
   --  check that a launch through its Launch interface fails, and that
   --  retiring it again fails. Destroying the test bank ends the
   --  command, and exec then frees the image, which test-boot checks.
   --  It reports a failed check on Standard_Output, and is True if they
   --  all passed.

   Retire_Test_Name : constant String :=
     "retire_test_with_a_name_longer_than_sixteen";
   --  The name of the program that Exec_Retire_Test installs.

   function Hand_Over_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Process_Banks   : Rose.Capabilities.Capability)
      return Boolean;
   --  The store's part of replacing a running process (ADR 0032, #863).
   --  Through Process_Banks, the store's interface for mem, make two
   --  sibling process banks in a test bank, for made-up processes Old and
   --  New, and launch a swap_probe, found through Find_Cap, against a
   --  sub-bank of Old's. Hand Old's bank over to New, and check that the
   --  owners swapped and the probe's charges moved; then end New, as mem
   --  ends the old version after the swap, and check that the probe
   --  still answers. Destroying the test bank ends the probe. It reports
   --  each check on Standard_Output, and is True if they all passed.

   function Start_Derived_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability)
      return Boolean;
   --  Derive Parent from Commands, the registry's Commands interface,
   --  and Child from Parent, and give them to the hold_derived command,
   --  found through Find_Cap, with Create_Endpoint, Standard_Output and
   --  Rescind_Cap for its roles (#691).  Hold_derived is persistent, so
   --  the checkpoint saves a process that names derivation records, and
   --  the first time it is restored, it checks that Child still works
   --  and is revoked when it rescinds Parent.  True if it was launched.

   function Start_Cap_Set_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_cap_set command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output, Commands and Cap_Sets for its
   --  roles (#1310). It makes a cap set through Cap_Sets, the cap set
   --  server's Bank_Constructor, with two persistent capabilities in it.
   --  Hold_cap_set and the cap set server are persistent, so the
   --  checkpoint saves the set, and each time hold_cap_set is restored,
   --  it checks the set. True if it was launched and made its set.

   function Start_Package_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Archives        : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_packages command, found through Find_Cap, with
   --  Create_Endpoint and Standard_Output for its roles, and Packages,
   --  the system's Packages.Maintenance, Archives, the Writable_Directory
   --  of the packages server's archives, and Library, the library's
   --  Directory, as its arguments (#2193). It is persistent, and the
   --  first time it is restored it checks that the test package that
   --  Packages_Test installed is still there, and then removes it. The
   --  caps stay init's. True if it was launched.

   function Start_Page_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_pages command, found through Find_Cap, in a bank
   --  of its own, with Create_Endpoint and Standard_Output for its roles
   --  (#975). It fills one and a half times Rose.Limits.Min_Memory_MB,
   --  more than the machine has, and checks it;
   --  it is persistent, and checks every page again each time it is
   --  restored. True if it was launched and its pages were filled.

   function Start_Caps_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_caps command, found through Find_Cap, with
   --  Create_Endpoint and Standard_Output for its roles (#1924). It makes
   --  2,000 caps for an endpoint of its own, more than restore could read
   --  for one process before #1924; it is persistent, and checks them
   --  each time it is restored. True if it was launched and its caps were
   --  made.

   function Start_Paused_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_paused command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output and a launcher of process_probe
   --  for its roles (ADR 0006, section 5; #2482). It holds a probe's
   --  pausable call, and checks at the first restore that the probe heard
   --  of it while the call waited. True if it was launched and took the
   --  call.

   function Start_Suspended_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_suspended command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output and a launcher of process_probe
   --  for its roles (ADR 0006, section 3; #1074). It keeps a probe
   --  suspended, and checks at each restore that it still is. True if it
   --  was launched and suspended its probe.

   function Start_Timer_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_timer command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output, Create_Signal and Timer for its
   --  roles (#1378). It keeps a timer set, sets it again each time it is
   --  restored, since the timer loses its timers at every boot, and says
   --  when it fires. True if it was launched and set its timer.

   function Start_Random_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_random command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output, Create_Signal and Random, the
   --  random driver's Entropy.Random, for its roles (#1877). It keeps
   --  bytes from the driver, and each time it is restored, says whether
   --  the driver refused to read until it was seeded again, and whether
   --  its bytes differ from those kept. True if it was launched.

   function Start_Open_Call_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_open_server and hold_open_lost commands, found
   --  through Find_Cap, two servers that hold a call until it is
   --  answered, the second transient, and then hold_open_calls, with
   --  Create_Endpoint and Standard_Output for its roles and the servers'
   --  Open_Hold interfaces for its arguments (#1068). It makes an open
   --  call to each, which both hold. After a restore, it says whether the
   --  call to the persistent server went on, and the other ended with
   --  Restarted. True if all three were launched.

   function Start_Task_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_tasks command, found through Find_Cap, with
   --  Create_Endpoint, Create_Signal, Standard_Output, Timer and Clock for
   --  its roles (#363). It runs two Ada tasks, and says when they have
   --  run, and when they carry on after a restore. True if it was
   --  launched.

   function Start_Thread_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch a hold_open_server, and then the hold_threads command, both
   --  found through Find_Cap, with Create_Endpoint, Create_Signal,
   --  Standard_Output, Timer and Clock for its roles, and the server's
   --  Open_Hold interface as Held (#1069). It runs three threads of
   --  Rose.Threads, and says when they have run, and when they carry on
   --  after a restore. True if both were launched.

   function Start_Transient_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_transient command, found through Find_Cap, in a
   --  bank of its own, with Create_Endpoint and Standard_Output for its
   --  roles (#524). It is transient: it writes a marker into its pages,
   --  which no checkpoint may save, and the restored system mustn't have
   --  it. True if it was launched and wrote its marker.

   function Replace_Held_File
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_file command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output, Commands and Cap_Sets for its
   --  roles. It launches a file, and holds a writer and a reader
   --  of it. Then replace the file's process with a new version, through
   --  Replace_Process, mem's Replacer (#867, ADR 0032). Hold_file is
   --  persistent, so the checkpoint saves it and the new version of the
   --  file, and the first time it is restored, it checks the file and its
   --  streams. True if the replacement committed.

   function Replace_Held_User
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch the hold_home command, found through Find_Cap, with
   --  Create_Endpoint, Standard_Output, Commands and Cap_Sets for its
   --  roles. It launches a home directory and a user server that holds
   --  it, and starts a session. Then replace the user server, and then
   --  the home directory, with new versions, through Replace_Process,
   --  mem's Replacer (#831, ADR 0032). Hold_home is persistent, so the
   --  checkpoint saves it and the new versions, and the first time it is
   --  restored, it checks the user's name, home directory and sessions.
   --  True if both replacements committed.

   function Replace_Auth
     (Find_Cap        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability;
      Control         : Rose.Capabilities.Capability)
      return Boolean;
   --  Replace auth, whose Replaceable interface is Control, with a new
   --  version of the auth command, found through Find_Cap, through
   --  Replace_Process, mem's Replacer (#831, ADR 0032). The new version
   --  takes the users from the old one, and its caps, so that the Auth
   --  and Auth_Admin caps that init and login hold reach it. True if the
   --  replacement committed.

   function User_Packages_Test
     (Standard_Output : Rose.Capabilities.Capability;
      User_Layers     : Rose.Capabilities.Capability;
      User            : Rose.Capabilities.Capability;
      Tests           : Rose.Capabilities.Capability)
      return Boolean;
   --  Check the layer of User's own packages that User_Layers, the
   --  packages server's Packages.User_Layers, gives (ADR 0077, section
   --  3; #2083): it finds a base command, and lists none of the user's
   --  packages; it installs the test package from Tests, the Directory
   --  of the test install's package, Rose.Core.Tests, beside the
   --  system's copy that
   --  Packages_Test left, from the same key, keeps its archive in the
   --  user's home/packages and charges it to the user's packages bank;
   --  the layer that User_Layers gives the user again lists it, finds
   --  its command and gives its library; it refuses a package from an
   --  untrusted key, and then removes the test package, leaving the
   --  user's layer empty. It reports each check on Standard_Output, and
   --  is True if they all passed.

end Init.Self_Tests;
