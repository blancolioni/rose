with Rose.Capabilities;

package Petal.Command_Launch is

   --  Running the commands that are installed in the command registry
   --  (ADR 0002). Petal reads a command's signature from its metadata,
   --  binds the words of the command line to its arguments, launches it,
   --  and calls its command endpoint with the arguments and the standard
   --  streams it declares.

   procedure Set_Random (Random : Rose.Capabilities.Capability);
   --  The random driver's Entropy.Random, which petal gives the
   --  commands with the Entropy.Random_Service role, or the null
   --  cap if there is none (ADR 0016; #1874).

   procedure Add_Secure_Scheme;
   --  Make petal's https scheme, after Set_Registry and the session's
   --  Set_System: from its Remote_Hosts and Resolver, as the http scheme
   --  is, and the default trust anchors, the Mozilla root bundle in
   --  //library/rose/core/roots.pem (ADR 0071, section 3; #1866).
   --  Without a network, http, or the bundle, or if http refuses, petal
   --  has no https scheme, and refuses https words as it refuses any
   --  scheme it doesn't know.

   procedure Set_Sink (Sink : Rose.Capabilities.Capability);
   --  The random driver's Entropy.Sink, which petal gives the commands
   --  with the Entropy.Sink_Service role, or the null cap if there is
   --  none (ADR 0016, section 4; #1875).

   procedure Set_User_Packages (Layer : Rose.Capabilities.Capability);
   --  The user's own layer of packages, a Packages.Maintenance, which
   --  petal gives the commands with the Packages.User_Packages role, or
   --  the null cap if there is none (ADR 0077, section 3; #2083).

   procedure Set_Accounting (Service : Rose.Capabilities.Capability);
   --  The kernel cap that makes accounts, Processes.Accounting_Service
   --  (ADR 0081, section 5; #2365), or the null cap if petal has none:
   --  its supervisor came before it, or it runs in a window.

   function Can_Time return Boolean;
   --  True if petal has the Accounting_Service cap, so that time can
   --  give each stage of a command an account (#1837).

   procedure Set_Registry
     (Commands : Rose.Capabilities.Capability;
      Terminal : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Http     : Rose.Capabilities.Capability;
      Stats    : Rose.Capabilities.Capability;
      Observe  : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability);
   --  Use Commands, the command registry's Commands interface, to find
   --  commands, give Terminal, the console, to a command with the
   --  Console role (#454), give Clock, the clock's Clock interface, to
   --  one with the Clock_Service role (ADR 0020), give Timer, the timer
   --  server's Timer interface, to one with the Timer_Service role
   --  (#1280), give Hosts and Status, the network's Remote_Hosts and
   --  Status, to one with the Remote_Hosts_Service and Status_Service
   --  roles, and bind in Network.Host and in Network.Service words with
   --  Hosts (#1188), give Resolver, dns's Resolver, to one with the
   --  Resolver_Service role, and look up the names in those words with it
   --  (#300), give Http, http's Network.HTTP, to one with the
   --  HTTP_Service role, and make petal's http scheme with it (ADR 0057,
   --  section 3; #1382), give Stats, observe's System_Statistics, to
   --  one with the System_Statistics_Service role (ADR 0054, section 6;
   --  #198), get an observer of petal's own bank from Observe,
   --  observe's Observing, for each command with the
   --  Session_Observer_Service role (section 2), give Windows, the
   --  console's Window_Opener for the session, to one with the
   --  Window_Service role (#1270), and ask Rights, the rights broker's
   --  Rights interface, for the authority of a command's categorised
   --  roles (ADR 0021). Petal's command declaration gives all twelve
   --  (rose-core-petal.idl). Hosts, Status, Resolver and Http are null if
   --  there is no network, Stats and Observe if observe isn't running,
   --  and Windows if the console has no display server: the command is
   --  given the null cap, and says so.

   procedure Run (Line : String);
   --  Run the command line Line: a command name and its arguments, as
   --  words separated by spaces. A word in double quotes can contain
   --  spaces. --help and --version are answered from the metadata, and
   --  launch nothing. "sudo CATEGORIES COMMAND [ARGUMENT]..." runs
   --  COMMAND with the authority of CATEGORIES, comma-separated: a
   --  category that the command does not need gets a warning, and a
   --  categorised role that none of them covers is refused (ADR 0021,
   --  section 2). cd and pwd are built in: they change and write petal's
   --  current directory (#342, #343). "> name" sends the command's
   --  standard output to the file name in the current directory,
   --  replacing it, and ">> name" adds to it; the file changes only if
   --  the command completes (#338). "first | second" runs a pipeline
   --  (ADR 0055): the commands run at once, each one's standard output
   --  the next one's standard input, through a pipe. Only the last can
   --  redirect its output, and then the file changes only if every
   --  command completes.
   --
   --  A last word that starts with & runs the command in the background,
   --  as a job named by the rest of the word, or by the command's name if
   --  there is none, and petal goes on at once. jobs lists the jobs, wait
   --  NAME waits for one, wait for all of them, and cancel NAME ends one
   --  (ADR 0002, section 8, as amended by #142). A pipeline, a
   --  redirection, standard input, the Console role, records written to
   --  the console, and files that petal opens for the command are refused
   --  in the background.

   function Interrupted return Boolean;
   --  True if the foreground command of the line that Run ran last was
   --  interrupted, by Ctrl-C at the console (#1076).

   procedure Collect_Jobs;
   --  Report each job that has ended since the last call, and release
   --  what petal kept for it. Run does this before each line; the reader
   --  does it before each prompt.

   function Has_Jobs return Boolean;
   --  True if a job hasn't been collected yet.

   procedure List_Commands
     (Prefix  : String;
      Process : not null access procedure (Name : String));
   --  Call Process with each command name that starts with Prefix, for
   --  completion (#791): petal's own, cd, pwd, jobs, wait, cancel, sudo
   --  and logout, and then the registry's, in order.

   procedure List_Options
     (Command : String;
      Prefix  : String;
      Process : not null access procedure
        (Name        : String;
         Takes_Value : Boolean));
   --  Call Process with each option of the command Command that starts
   --  with Prefix, for completion (#791): its name as it is written after
   --  "--", and whether it takes a value after "=". Nothing is called if
   --  Command isn't in the registry.

   procedure Wait_For_Jobs (Name : String);
   --  Collect jobs until the job Name has ended, or until every job has,
   --  if Name is "". The wait command does this, and so does petal at the
   --  end of a startup file when it isn't interactive (#1327).

end Petal.Command_Launch;
