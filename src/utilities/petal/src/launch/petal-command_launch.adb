with Rose.System_Calls.Own_Bank;
with System.Storage_Elements;

with Ada.Containers.Ordered_Maps;
with Ada.Unchecked_Deallocation;
with Interfaces;

with Ada_Text_IO;

with Rose.Core.Names_Client;
with Rose.Core.Prompt_Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Scheme;
with Rose.Interfaces.Network.Http.Client;
with Rose.Interfaces.Network.Host.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Observer.Client;
with Rose.Interfaces.Processes.Observing.Client;
with Rose.Interfaces.Processes.Tracer.Client;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Users.Rights.Client;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Toolbar_Display;
with Rose.Interfaces.Screens.Session_Opener.Client;
with Rose.Interfaces.Screens.Toolbar_Opener.Client;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Users.User.Client;
with Rose.Clock;
with Rose.Invocation;
with Rose.Launch_Manifests;
with Rose.Local_Zone;
with Rose.Limits;
with Rose.Objects;
with Rose.System_Calls;
with Rose.Standard_Streams;
with Rose.Trace;
with Rose.Words;

with Petal.Adapters;
with Petal.Command_Lines;
with Petal.Pipes;
with Petal.Privileges;
with Petal.Removals;
with Petal.Runners;
with Petal.Serving;
with Petal.Session;
with Petal.Timing;
with Petal.Zones;
with Rose.Command_Signatures.Help;
with Petal.Stream_Types;
with Petal.Views;
with Petal_Interpreter;

package body Petal.Command_Launch is

   use Rose.Command_Signatures;
   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Capability_Identifier;
   use type Petal.Adapters.Adapter_Id;
   use type Petal.Pipes.Pipe_Id;
   use type Petal.Runners.Runner_Id;
   use type Rose.Words.Word;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   Commands_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The command registry's Commands interface, which petal also gives
   --  to a command that has the Find_Command role.

   Registry : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   --  The same Commands interface, opened, to find commands.

   Terminal_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The console's Terminal, for the Console role (#454).

   Console : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
   --  The same Terminal, opened, if there is one.

   Line_Interrupted : Boolean := False;
   --  The foreground command of the line that Run is running, or ran
   --  last, was interrupted (#1076).

   procedure Set_Interrupt (Signal : Rose.Capabilities.Capability);
   --  Have Ctrl-C at the console invoke Signal, or nothing if it is the
   --  null cap, if petal has a console.

   Clock_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The clock's Clock interface, for the Clock_Service role (ADR 0020).

   Timer_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The timer server's Timer interface, for the Timer_Service role
   --  (#1280).

   Hosts_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The network's Remote_Hosts, for the Remote_Hosts_Service role, and
   --  to bind Network.Host and Network.Service words with (ADR 0007,
   --  section 11; #1188).

   Hosts : Rose.Interfaces.Network.Remote_Hosts.Client.Remote_Hosts_Client;
   --  The same Remote_Hosts, if there is one.

   Status_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The network's Status, for the Status_Service role (#1188).

   Resolver_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  dns's Resolver, for the Resolver_Service role, and to look up the
   --  names in Network.Host and Network.Service words with (#300).

   Resolver : Rose.Interfaces.Network.Resolver.Client.Resolver_Client;
   --  The same Resolver, if there is one.

   Http_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  http's Network.HTTP, for the HTTP_Service role, which petal makes
   --  its http scheme with (ADR 0057, section 3; #1382).

   Random_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The random driver's Entropy.Random, for the
   --  Entropy.Random_Service role (ADR 0016; #1874), or null.

   Sink_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The random driver's Entropy.Sink, for the Entropy.Sink_Service
   --  role (#1875), or null.

   User_Layer_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The user's own layer of packages, for the Packages.User_Packages
   --  role (#2083), or null.

   Accounting_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The kernel cap that makes accounts (ADR 0081, section 5; #2365), or
   --  null.

   Stats_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  observe's System_Statistics, for the System_Statistics_Service role
   --  (ADR 0054, section 6; #198), or null if observe isn't running.

   Observing_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  observe's Observing, which gives petal an observer of its own bank
   --  for each command with the Session_Observer_Service role (ADR 0054,
   --  section 2; #198), or null if observe isn't running.

   Observing : Rose.Interfaces.Processes.Observing.Client.Observing_Client;
   --  A client of Observing_Cap, if there is one. It is never closed: the
   --  cap is the session's.

   type Observer_Scope is (Session_Scope, User_Scope);
   --  Whose processes an observer that petal gives a command sees: those
   --  under petal's own bank, for the Session_Observer_Service role, or
   --  under the user's bank, for the User_Observer_Service role (ADR
   --  0054, section 2; #1446).

   type Observer_Clients is
     array (Observer_Scope)
     of Rose.Interfaces.Processes.Observer.Client.Observer_Client;

   type Tracer_Clients is
     array (Observer_Scope)
     of Rose.Interfaces.Processes.Tracer.Client.Tracer_Client;
   --  The tracers for the Session_Tracer_Service and User_Tracer_Service
   --  roles, of the same scopes as the observers (ADR 0083, section 2).

   type Scope_Flags is array (Observer_Scope) of Boolean;

   Observer_Tokens : array (Observer_Scope) of Rose.Words.Word_64 :=
                       (others => 0);
   Have_Token      : Scope_Flags := (others => False);
   --  The Observer_Token of each scope's bank, which petal asks for the
   --  first time a command has one of the scope's roles, an observer's or
   --  a tracer's: its own bank's, and the
   --  user's, which the session's User gives. A restore makes a token
   --  name nothing, and then petal asks again.

   Session_User      : Rose.Interfaces.Users.User.Client.User_Client;
   Session_User_Open : Boolean := False;
   --  A client of the session's User, opened the first time petal asks
   --  it for the user's bank's token. It is never closed: the cap is the
   --  session's.

   Windows_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The console's Window_Opener for the session, for the Window_Service
   --  role (#1270), or null.

   function Names_Service return Rose.Capabilities.Capability;
   --  The Directory_Names cap of the session's names server, for the
   --  Files.Named_Directories role (ADR 0045, section 3; #1396), or null
   --  if petal can't start one. Petal starts it the first time, in its
   --  own bank, which keeps it for the rest of the session, saved and
   --  restored with petal, and names every directory of its table there
   --  (Petal.Session.Set_Names_Server).

   Opener : Rose.Interfaces.Screens.Toolbar_Opener.Client
     .Toolbar_Opener_Client;
   --  A client of Windows_Cap, which is the console's Toolbar_Opener too,
   --  for the surfaces of commands with the Surface_Service role (#1330),
   --  in a tile or in the toolbar (ADR 0058). It is never closed: the cap
   --  is the session's.

   Rights_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The rights broker's Rights interface, which grants the authority of
   --  a categorised role (ADR 0021).

   Rights : Rose.Interfaces.Users.Rights.Client.Rights_Client;
   --  The same Rights interface, opened, if there is one.

   Own_Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Own_Bank_Open : Boolean := False;
   --  Petal's own bank (ADR 0015), opened the first time a command has
   --  the Storage_Service role, and kept open, since its cap is the
   --  process's.

   Max_Words : constant := Petal.Command_Lines.Max_Words;
   subtype Word_Array is Petal.Command_Lines.Word_Array;
   --  The words of a command line.

   Max_Stages : constant := Petal.Command_Lines.Max_Stages;

   type Page_Buffer is
      record
         Bytes : Storage_Array (1 .. 4096);
      end record
     with Alignment => 4096;

   Argument_Buffers : array (0 .. Max_Stages) of Page_Buffer;
   --  The buffers of launch invocations, which the kernel shares with the
   --  command page by page: 0 for a command on its own, and one for each
   --  command of a pipeline, since they are all bound before any of them
   --  starts (ADR 0055, section 3).

   Manifest : Rose.Launch_Manifests.Writer;
   --  The names of what a launch call sends (ADR 0052), which is the first
   --  item of its buffer.

   --  A pipeline (ADR 0055): its stages, the pipes between them, and the
   --  bank that holds the pipes. Pipe K joins stage K to stage K + 1.
   --  Petal runs one pipeline at a time.

   Stage_Count : Natural := 0;
   --  The number of stages of the pipeline being run, or 0.

   Stage_Words : Word_Array;
   Stages      : Petal.Command_Lines.Stage_Array;
   --  The pipeline's words, and each stage's.

   type Pipe_Ends is
      record
         Id     : Petal.Pipes.Pipe_Id := Petal.Pipes.No_Pipe;
         --  The pipe, which petal serves (#2054). Petal discards it when
         --  the line ends, unless a background job has taken it.
         Writer : Rose.Interfaces.Streams.Releasable_Writer.Client
           .Releasable_Writer_Client;
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Open   : Boolean := False;
         --  Petal has both ends.
         Closed : Boolean := False;
         --  Petal has released the reader.
         Writer_Moved : Boolean := False;
         --  The writer's caps are its stage's runner's, which releases
         --  the writer and deletes them (Petal.Runners).
         Adapted : Boolean := False;
         --  The stage before the pipe writes records and the stage after
         --  it reads text: a text adapter of petal's own writes the
         --  records into the pipe as text, in canonical form (ADR 0055,
         --  section 3; Petal.Adapters).
         Adapter : Petal.Adapters.Adapter_Id := Petal.Adapters.No_Adapter;
         Adapter_Open : Boolean := False;
         --  The adapter has started, and has the pipe's writer, which it
         --  releases when it ends. Its stage's runner, once it has one,
         --  ends it.
      end record;

   Pipes : array (1 .. Max_Stages) of Pipe_Ends;

   type Stream_Kind is (No_Stream, Text_Stream, Record_Stream, Any_Record);
   --  What a stage reads from its pipe, or writes to it: nothing, text,
   --  the records of one record type, or those of the type parameter of
   --  a generic command, which are those of the stage before it.

   Max_Record_Name : constant := 80;

   type Stage_Stream is
      record
         Kind   : Stream_Kind := No_Stream;
         Name   : String (1 .. Max_Record_Name);
         Length : Natural := 0;
         Has_Id : Boolean := False;
         Id     : Interfaces.Unsigned_64 := 0;
      end record;
   --  A stage's stream, with its record type's name for Record_Stream.
   --  Any_Record has the type id of its records if petal knows it, from
   --  the header of the list file that a generic command reads (#1743).

   Stage_Outputs : array (1 .. Max_Stages) of Stage_Stream;
   --  What each stage writes to its pipe, once it is bound.

   Max_Chosen_Columns : constant := 200;
   Chosen_Columns     : String (1 .. Max_Chosen_Columns);
   Chosen_Length      : Natural := 0;
   Has_Chosen         : Boolean := False;
   --  The columns that a pipeline's last word, columns, names for the
   --  table at the console (#1403), which Run_Pipeline takes off as it
   --  finds the stages.

   Pipeline_Bank      : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Have_Pipeline_Bank : Boolean := False;
   --  The bank of the pipes, a sub-bank of petal's own. The commands
   --  before the last are launched in it too, so that destroying it ends
   --  the pipeline.

   Pipeline_Started   : Boolean := False;
   --  The last stage has started, and so have the others.
   Pipeline_Aborted   : Boolean := False;
   --  A stage couldn't be started, and the bank was destroyed.
   Pipeline_Completed : Boolean := True;
   --  Every stage that has ended completed.

   --  Background jobs (ADR 0002, section 8, as amended by #142 and
   --  #1969). A job's command runs in a bank of its own below petal's,
   --  and a runner task makes its launch call (Petal.Runners), which
   --  reports the end with the job's identifier. The reports wait in
   --  Job_Ends, and petal collects the jobs that have ended before each
   --  line, and in wait.

   Max_Job_Name : constant := 32;
   Max_Job_Line : constant := 80;

   Max_Run_Depth : constant := 8;
   Run_Depth     : Natural := 0;
   --  How many files run is running, one inside another (#1642). Each
   --  holds a reader and a line on petal's stack, so a file that runs
   --  itself is stopped at Max_Run_Depth.

   Max_Job_Message : constant := 200;

   type Job_End_Report is
      record
         Identifier : Rose.Objects.Capability_Identifier := 0;
         Status     : Rose.Words.Word := 0;
         Failed     : Boolean := False;
         Closed     : Boolean := False;
         Length     : Natural := 0;
         Message    : String (1 .. Max_Job_Message);
      end record;
   --  What a runner said about a job's end: the identifier it was
   --  started with, the command's status, whether the launch call
   --  failed, whether its output was closed, and its message.

   Max_Job_Ends : constant := 32;

   type Job_End_Array is array (1 .. Max_Job_Ends) of Job_End_Report;

   protected Job_Ends is

      entry Put (Report : Job_End_Report);
      --  Keep Report after the others, once fewer than Max_Job_Ends are
      --  kept.

      procedure Get
        (Report : out Job_End_Report;
         Found  : out Boolean);
      --  Take the first report, if there is one.

   private
      Reports    : Job_End_Array;
      First      : Positive := 1;
      Count      : Natural := 0;
   end Job_Ends;
   --  The job ends that the runners reported and the main task has not
   --  collected yet (#1969).

   Last_Identifier : Rose.Objects.Capability_Identifier := 0;
   --  The identifier of the cap of the last job that was started. They
   --  are given in order, and not reused until they wrap, and then not
   --  while a job has one, so that the report of a cancelled job's
   --  runner isn't taken for a new job's.

   type Grant_Word_Array is array (1 .. Max_Role_Caps) of Rose.Words.Word;
   type Grant_Cap_Array is
     array (1 .. Max_Role_Caps) of Rose.Capabilities.Capability;

   Max_Servers : constant := 2 + Petal.Command_Lines.Max_Bindings;
   --  An interpreter that the command is given, one that it serves, and
   --  the commands that give the roles that "with" names (#2228).

   type Server_Bank_Array is
     array (1 .. Max_Servers)
     of Rose.Interfaces.Storage.Bank.Client.Bank_Client;

   type Server_Cap_Array is
     array (1 .. Max_Servers) of Rose.Capabilities.Capability;

   type Held_Resources is limited
      record
         Grants       : Grant_Word_Array := (others => 0);
         Granted_Caps : Grant_Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Grant_Count  : Natural := 0;
         --  The grants that the rights broker made for the command's
         --  categorised roles, and their caps.
         Surface      : Rose.Interfaces.Screens.Surface.Client
           .Surface_Client;
         Have_Surface : Boolean := False;
         --  The surface for the command's Surface_Service role, which
         --  petal asks the console for, and releases when the command
         --  ends, even if the command didn't, so that a command that
         --  fails leaves no window behind (ADR 0022, as amended by
         --  #1330).
         Bank         : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
         Have_Bank    : Boolean := False;
         --  The bank for the command's Storage_Service role: a sub-bank
         --  of petal's own, with no limits of its own, so that the
         --  session's limits apply. Petal destroys it when the command
         --  ends, which releases what the command reserved from it
         --  (#517).
         Observers     : Observer_Clients;
         Have_Observer : Scope_Flags := (others => False);
         --  The observers for the command's Session_Observer_Service and
         --  User_Observer_Service roles. Each command gets its own,
         --  which petal releases when the command ends, so that no
         --  command can release another's, and none keeps one once it
         --  has ended (ADR 0054, section 2).
         Tracers       : Tracer_Clients;
         Have_Tracer   : Scope_Flags := (others => False);
         --  The tracers for the command's Session_Tracer_Service and
         --  User_Tracer_Service roles, given and released as the
         --  observers are (ADR 0083, section 2).
         Server_Banks  : Server_Bank_Array;
         Server_Caps   : Server_Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Server_Interrupts : Server_Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Server_Count  : Natural := 0;
         --  The banks of the commands that serve an interpreter for the
         --  command, or of the command itself if it serves one, and
         --  petal's caps of their interpreters, and of their Interrupts
         --  (#1579). Destroying a bank ends its command, which petal does
         --  when the command ends (#1632).
      end record;

   Held : array (0 .. Max_Stages) of aliased Held_Resources;
   --  What petal got for a command that it waits for, and releases when
   --  the command ends: slot 0 for a command on its own, and slot K for
   --  stage K of a pipeline. A job's are in its Job_Record.

   type Identifier_Array is
     array (1 .. Max_Stages) of Rose.Objects.Capability_Identifier;
   type Held_Array is array (1 .. Max_Stages) of aliased Held_Resources;
   type Stage_Flags is array (1 .. Max_Stages) of Boolean;
   type Reader_Array is
     array (1 .. Max_Stages)
     of Rose.Interfaces.Streams.Releasable_Reader.Client
       .Releasable_Reader_Client;
   type Pipe_Array is array (1 .. Max_Stages) of Petal.Pipes.Pipe_Id;

   Max_Failure : constant := 200;

   type Job_Record is limited
      record
         Started       : Boolean := False;
         --  The job's runner has made the launch call.
         Identifier    : Rose.Objects.Capability_Identifier := 0;
         Name          : String (1 .. Max_Job_Name);
         Name_Length   : Natural := 0;
         Line          : String (1 .. Max_Job_Line);
         Line_Length   : Natural := 0;
         Bank          : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
         --  The job's bank, below petal's: destroying it ends the job.
         Network       : Rose.Capabilities.Capability_Array
           (1 .. Max_Arguments) :=
           (others => Rose.Capabilities.Null_Capability);
         Network_Count : Natural := 0;
         --  The Hosts and Services that petal got for the job's words.
         Held          : aliased Held_Resources;
         --  What petal got for the job's command, which outlasts the call
         --  that started it.

         --  A job that is a pipeline (#1723): each stage's command runs
         --  in the pipeline's bank, which is the job's Bank, under a
         --  runner of its own, which reports its end with an identifier
         --  of its own. The job ends when every stage has.

         Stage_Count   : Natural := 0;
         --  The number of stages, or 0 for a command on its own, whose
         --  resources are Held above.
         Stage_Ids     : Identifier_Array := (others => 0);
         --  The identifier that each stage's runner reports its end with,
         --  or 0 if it has none (yet).
         Stage_Held    : Held_Array;
         --  What petal got for each stage's command.
         Stage_Ended   : Stage_Flags := (others => False);
         Readers       : Reader_Array;
         Reader_Open   : Stage_Flags := (others => False);
         --  The reader of the pipe after each stage, which petal closes
         --  when the stage after the pipe ends, so that a stage that is
         --  still writing to it stops (ADR 0055, section 1).
         Pipes         : Pipe_Array := (others => Petal.Pipes.No_Pipe);
         --  The pipe after each stage, which petal discards when the job
         --  ends (#2054).
         Failed        : Boolean := False;
         Failure       : String (1 .. Max_Failure);
         Failure_Length : Natural := 0;
         --  A stage that failed, and the first failure's message.
      end record;

   type Job_Access is access Job_Record;

   procedure Free is
     new Ada.Unchecked_Deallocation (Job_Record, Job_Access);

   package Job_Maps is
     new Ada.Containers.Ordered_Maps
       (Key_Type     => Rose.Objects.Capability_Identifier,
        Element_Type => Job_Access);

   Jobs : Job_Maps.Map;

   Stage_Jobs : Job_Maps.Map;
   --  The jobs that are pipelines, by the identifier of each of their
   --  stages' runners, which report their ends with it (#1723).

   function Next_Identifier return Rose.Objects.Capability_Identifier;
   --  An identifier for a job's cap, or a stage's, that no job or stage
   --  has: the one after Last_Identifier, wrapping.

   procedure Forget_Stages (Job : Job_Access);
   --  Take Job's stages out of Stage_Jobs.

   procedure End_Stage
     (Job     : in out Job_Access;
      Stage   : Positive;
      Status  : Rose.Words.Word;
      Message : String;
      Failed  : Boolean;
      Closed  : Boolean);
   --  Stage of the pipeline Job has ended, with the reply that its
   --  runner reported: release what petal got for it, release the reader
   --  of the pipe it read from, and, once every stage has ended, end the
   --  job, which then is null.
   --  The jobs, by the identifier of the cap that their stage reports the
   --  end with, and so in the order they started, until the identifiers
   --  wrap. There is no limit of petal's own: each job is two processes,
   --  and the kernel's limit on processes comes first.

   type Bound_Value is
      record
         Is_Set    : Boolean := False;
         Word      : Rose.Words.Word := 0;
         From_Line : Boolean := True;
         Text      : Slice;
         Cap       : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Selector  : Rose.Words.Word := 0;
         --  For an argument whose type is a list of interfaces, which of
         --  them Cap is for: 0 for the first (ADR 0012, section 6).
         Network   : Boolean := False;
         --  Cap is a Host or a Service that petal got for the command, and
         --  deletes when it ends (#1188).
         Path      : Slice;
         --  The word in the command line that named the file to read, or
         --  the directory to make a version in.
         Into_Directory : Boolean := False;
         --  A version argument whose word named a directory: the version
         --  is made in it once every word is bound, named after the one
         --  file that the command reads (#1384).
         Interpreter : Boolean := False;
         --  An interpreter argument, whose word Text names the command
         --  that petal launches to serve it, once every word is bound
         --  (#1632).
         Interrupt   : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         --  For an interpreter argument, the signal cap for the Interrupt
         --  of the command that serves it, which petal keeps in
         --  Server_Interrupts, for a front end (#1579).
      end record;
   --  The value bound to an argument: a data word, the text of a String
   --  in the command line or in the signature's default, or the cap of
   --  an interface.

   type Bound_Value_Array is array (1 .. Max_Arguments) of Bound_Value;

   type Output_Kind is (Console_Output, Replace_Output, Append_Output);

   type Redirection is
      record
         Kind   : Output_Kind := Console_Output;
         Target : Slice;
      end record;
   --  Where a command's standard output goes: to petal's own, or to the
   --  file whose name is Target in the command line, which "> name"
   --  replaces and ">> name" adds to (#338).

   type Surface_Place is
      record
         In_Toolbar : Boolean := False;
         Width      : Rose.Words.Word := 0;
         At_End     : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End :=
           Rose.Interfaces.Screens.Toolbar_Display.Right;
      end record;
   --  Where a command's Surface_Service surface goes: a tile, as the
   --  layout places it, or the display server's toolbar, Width pixels
   --  wide at At_End, which "toolbar END WIDTH" asks for (ADR 0058,
   --  section 7).

   In_Tile : constant Surface_Place := (others => <>);

   function Place_Of
     (Prefixes : Petal.Command_Lines.Prefix_Set)
      return Surface_Place
   is (if Prefixes.In_Toolbar
       then (In_Toolbar => True,
             Width      => Rose.Words.Word (Prefixes.Width),
             At_End     =>
               (case Prefixes.Side is
                   when Petal.Command_Lines.Left_Side  =>
                     Rose.Interfaces.Screens.Toolbar_Display.Left,
                   when Petal.Command_Lines.Right_Side =>
                     Rose.Interfaces.Screens.Toolbar_Display.Right))
       else In_Tile);

   procedure Report_Prefixes
     (Line     : String;
      Words    : Word_Array;
      Prefixes : Petal.Command_Lines.Prefix_Set;
      Result   : Petal.Command_Lines.Prefix_Result);
   --  Report why Read_Prefixes didn't read the prefixes of a command
   --  whose words are Words.

   Metadata : String (1 .. Max_Text)
     with Alignment => Rose.Limits.Page_Size;
   Current  : Signature;
   --  The metadata and signature of the command being run. They are too
   --  big for petal's stack. Exec writes the metadata straight into
   --  Metadata, which is the buffer of the Metadata call (#1904).

   procedure Error (Message : String);
   --  Report Message on standard error.

   procedure Warn (Message : String);
   --  Report the warning Message. The command still runs.

   --  Each form of a file has a text form (ADR 0047, section 6), which
   --  petal binds as it does the file's: the file command serves every
   --  ordinary file as text, so the caps that a directory gives are
   --  already caps of the text interfaces. Until directories record kinds
   --  (#1155), petal can't tell a file that isn't text, such as one of
   --  isofs, and a command given one fails at its first line call.

   function Is_File_Name (Name : String) return Boolean
   is (Name = "Files.File" or else Name = "Text.Lines");

   function Is_Writable_File_Name (Name : String) return Boolean
   is (Name = "Files.Writable_File" or else Name = "Text.Writable_Lines");

   function Is_Version_Name (Name : String) return Boolean
   is (Name = "Files.Transactional_Writable_File"
       or else Name = "Text.Transactional_Lines"
       or else Name = "Streams.Transactional_Rewritable");

   function Is_URL_Target
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Value (Item, Argument.Interface_Name)
         = "Streams.Transactional_Rewritable");
   --  True if Argument, an in version argument, can be given a URL's
   --  target (ADR 0057, section 7): only Streams.Transactional_Rewritable
   --  is no more than a target is. A version of a file or of lines has a
   --  size, readers and more, which a URL hasn't.

   function Is_Removable
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Value (Item, Argument.Interface_Name) = "Common.Removable");
   --  True if Argument is an in Common.Removable, which is given a path or
   --  a URL to remove (ADR 0057, section 8).

   function Is_In_File
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Is_File_Name (Value (Item, Argument.Interface_Name)));
   --  True if Argument is an in File, which names a file in the current
   --  directory (#344). It must be given, unless it has a default.

   function Is_Writable_File
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Is_Writable_File_Name
                  (Value (Item, Argument.Interface_Name)));
   --  True if Argument is an in Writable_File, which names a file in the
   --  current directory. The command gets the file itself, which must
   --  exist (ADR 0026).

   function Is_Network_Argument
     (Item     : Signature;
      Argument : Argument_Record;
      Name     : String)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Argument.Accept_Count = 0
       and then Value (Item, Argument.Interface_Name) = Name);
   --  True if Argument is an in argument of the network interface Name,
   --  whose word petal looks up with the network's Remote_Hosts, and
   --  never as a path (ADR 0007, section 11).

   function Is_Interpreter_Argument
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Argument.Accept_Count = 0
       and then Value (Item, Argument.Interface_Name)
                  = "Commands.Interpreter");
   --  True if Argument is an in Commands.Interpreter, whose word names a
   --  command that serves one (#1632).

   function Result_Of
     (Item           : Signature;
      Interface_Name : String)
      return Natural;
   --  The index in Item.Results of the cap of Interface_Name that the
   --  command completes with, and then serves, or 0 if it has none: a
   --  Commands.Interpreter (#1632), or the cap of a role that "with"
   --  gives (#2228).

   function Is_Transactional_File
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Argument.Transactional
       and then Is_Version_Name (Value (Item, Argument.Interface_Name)));
   --  True if Argument is an in Transactional_Writable_File, which names
   --  a file in the current directory. The command gets a version of it,
   --  or of a new file if there is none, and commits it (ADR 0026).

   type Interface_Kind is
     (Directory_Kind, Fixed_Directory_Kind, Writable_Directory_Kind,
      File_Kind, Writable_File_Kind, Transactional_File_Kind, Other_Kind);
   --  What petal binds a name to, for one interface of an argument's list.

   function Form_Name
     (Item     : Signature;
      Argument : Argument_Record;
      Form     : Natural)
      return String
   is (if Form = 0 then Value (Item, Argument.Interface_Name)
       else Value (Item, Argument.Accepts (Form).Interface_Name));
   --  The name of the interface Form of Argument's list: 0 for the first,
   --  which the argument declares, and N for the Nth after it.

   function Kind_Of
     (Item     : Signature;
      Argument : Argument_Record;
      Form     : Natural)
      return Interface_Kind
   is (if Form_Name (Item, Argument, Form) = "Files.Directory"
       then Directory_Kind
       elsif Form_Name (Item, Argument, Form) = "Files.Fixed_Directory"
       then Fixed_Directory_Kind
       elsif Form_Name (Item, Argument, Form) = "Files.Writable_Directory"
         or else Form_Name (Item, Argument, Form)
                   = "Files.Rekinding_Directory"
       then Writable_Directory_Kind
       elsif Is_File_Name (Form_Name (Item, Argument, Form))
       then File_Kind
       elsif Is_Writable_File_Name (Form_Name (Item, Argument, Form))
       then Writable_File_Kind
       elsif Is_Version_Name (Form_Name (Item, Argument, Form))
         and then (if Form = 0 then Argument.Transactional
                   else Argument.Accepts (Form).Transactional)
       then Transactional_File_Kind
       else Other_Kind);
   --  The kind of the interface Form of Argument's list.

   function View_Of
     (Item     : Signature;
      Argument : Argument_Record)
      return Petal.Session.Directory_View
   is (if Is_Writable_Directory (Item, Argument)
       then Petal.Session.Writable_View
       else Petal.Session.Read_Only_View);
   --  The view of a directory that Argument, an in Directory or an in
   --  Writable_Directory, is granted.

   procedure Launch
     (Command_Name : String;
      Item         : Signature;
      Client       : in out Rose.Interfaces.Processes.Launch.Client
        .Launch_Client;
      Line         : String;
      Words        : Word_Array;
      Count        : Natural;
      Sudo         : String;
      Output       : Redirection;
      Stage        : Natural;
      Start_Before : access procedure (Started : out Boolean);
      Job          : Job_Access;
      Place        : Surface_Place;
      Bound        : Petal.Command_Lines.Binding_Set);
   --  Bind words 2 .. Count of Line to the arguments of Item, launch the
   --  command through Client, and call it. Sudo is the categories that
   --  the user named with sudo, separated by commas, or "" for no sudo.
   --  Output is where the command's standard output goes. Place is where
   --  its Surface_Service surface goes; a command with no such role can't
   --  go in the toolbar. Bound is the roles that "with" gives, each the
   --  cap of a command that petal starts for it (#2228).
   --
   --  Stage is 0 for a command on its own, and its number for a stage of
   --  a pipeline (ADR 0055, section 3). Its input is then the pipe from
   --  the stage before it, if there is one, and its output the pipe to
   --  the stage after it, if there is one. A stage that isn't the last
   --  is bound, and then binds the rest of the pipeline (Run_Stage), the
   --  last of which starts every stage before it with Start_Before, in
   --  order, and then calls its own command. A stage before the last is
   --  called through a runner (Petal.Runners), and once the stage after
   --  it has ended, it closes the pipe between them and waits for its
   --  runner:
   --  so the stages end from right to left, each as its own call to
   --  Launch returns.
   --
   --  Job is null for a command that petal waits for, and otherwise the
   --  background job, which petal has named: the command runs in the
   --  job's bank, under a runner, Launch returns once it has started, and
   --  sets Job.Started (ADR 0002, section 8, as amended by #142).

   procedure Run_Stage
     (Line         : String;
      Stage        : Positive;
      Start_Before : access procedure (Started : out Boolean);
      Job          : Job_Access);
   --  Run stage Stage of the pipeline whose words are Stage_Words, with
   --  Start_Before to start the stages before it (see Launch), as a
   --  stage of Job if it isn't null.

   procedure Run_Pipeline
     (Line  : String;
      Words : Word_Array;
      Count : Natural;
      Job   : Job_Access := null);
   --  Run the pipeline whose words are Words (1 .. Count) (ADR 0055,
   --  section 3), or start it as the background job Job, which is
   --  started if Job.Started (#1723).

   procedure Close_Reader (Pipe : Positive);
   --  The stage after pipe Pipe has ended: release the pipe's reader, so
   --  that a write to it fails, and the stage before it stops if it is
   --  still writing (ADR 0055, section 1).

   procedure Abort_Pipeline;
   --  A stage couldn't be started: destroy the pipeline's bank, which
   --  ends the stages that were started and the pipes, so that their
   --  runners' calls fail.

   function Lower (Text : String) return String;

   --  Find the registry, and the caps for deleting caps, the first time.

   procedure Reset_Console;
   --  A command that had the console has ended: turn line editing and
   --  echo back on, and the attributes off, whatever it left (#734).

   procedure Cancel_Job (Name : String);
   --  Destroy the bank of the job Name, which ends it at once, and report
   --  it as cancelled.

   procedure End_Job (Job : in out Job_Access; Report : String);
   --  Job has ended, or is to end: report it with Report, destroy its
   --  bank, release what petal kept for it, take it out of Jobs, and free
   --  it.

   function Seconds_Image (Nanoseconds : Rose.Words.Word_64) return String;
   --  Nanoseconds as seconds to the microsecond, as "0.229412 s".

   function Find_Job (Name : String) return Job_Access;
   --  The job named Name, or null.

   procedure List_Jobs;
   --  Write each job's name and command line.

   procedure Handle_Job_End (Report : Job_End_Report);
   --  Collect the job that Report is from, if it is still one: a report
   --  from a stage that is no longer a job's is dropped.

   procedure Report_End
     (Identifier : Rose.Objects.Capability_Identifier;
      Status     : Rose.Words.Word;
      Message    : String;
      Failed     : Boolean;
      Closed     : Boolean);
   --  The runners' report handler (Petal.Runners): keep the report of a
   --  job's end, or a stage's, and tell the main task. With Max_Job_Ends
   --  kept, the runner waits until Collect_Jobs takes them.

   function New_Server_Bank
     (H : in out Held_Resources)
      return Rose.Capabilities.Capability;
   --  Make a bank below petal's own for a command that serves an
   --  interpreter, keep it in H, and return its cap; or the null cap if
   --  petal has no bank, or can't make one, or H has no room.

   procedure Read_Signature
     (Client : in out Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Into   : in out Signature);
   --  Read the metadata of the command that Client launches into
   --  Metadata, and its signature into Into, which isn't Valid if the
   --  metadata can't be read.

   procedure Release_Servers_Of (H : in out Held_Resources);
   --  Destroy the banks in H of the commands that serve interpreters,
   --  which ends them, and delete petal's caps to them and to their
   --  interpreters.

   procedure Run_Prompt
     (Interpreter : Rose.Capabilities.Capability;
      Interrupt   : Rose.Capabilities.Capability);
   --  Launch prompt, the terminal front end, with the console and
   --  Interpreter, and wait until it completes, when the user ends the
   --  input (ADR 0063; #1632). Interrupt is the signal cap for the
   --  Interrupt of the command that serves Interpreter, which prompt
   --  gives the console while each line runs (#1579).

   type Server_Start is
     (Started, Not_Found, Not_A_Command, Wrong_Result,
      Needs_Argument, Needs_Console, Unsupported_Role, Missing_Role,
      No_Bank, Not_Started, No_Result);

   procedure Start_Server
     (Name           : String;
      Interface_Name : String;
      H              : in out Held_Resources;
      Cap            : out Rose.Capabilities.Capability;
      Interrupt      : out Rose.Capabilities.Capability;
      Result         : out Server_Start);
   --  Launch the command Name in a bank of its own, kept in H, with its
   --  default arguments and petal's streams, and return the cap of
   --  Interface_Name that it completes with, and goes on to serve, as
   --  Cap: an interpreter (#1632), or a role's cap that "with" gives
   --  (#2228). Return the signal cap for its Interrupt as Interrupt,
   --  which H keeps too (#1579). The command can't have the console,
   --  which the command it serves may have, nor roles that petal gets
   --  for each command, such as a bank or a grant.

   Server_Signature : Signature;
   --  The signature of the command that Start_Server launches, which is
   --  read while Current is the command it serves.

   Server_Buffer : Page_Buffer;
   --  The buffer of Start_Server's launch invocation.

   procedure Release_Bank_Of (H : in out Held_Resources);
   --  Destroy the bank in H, if the command was given one, and delete
   --  petal's caps to it.

   procedure Release_Grants_Of (H : in out Held_Resources);
   --  Tell the broker that the command whose grants are in H has
   --  finished, so that it revokes them, and delete petal's copies of
   --  their caps.

   procedure Release_Observer_Of (H : in out Held_Resources);
   --  Release the observers and the tracers in H, if the command was
   --  given any, and delete petal's caps to them.
   --  Release the observer in H, if the command was given one, and delete
   --  petal's caps to it. The command may have released it already,
   --  which makes the release fail.

   procedure Release_Surface_Of (H : in out Held_Resources);
   --  Release the surface in H, if the command was given one, and delete
   --  petal's caps to it. The command may have released it already,
   --  which makes the release fail.

   package Help is
     new Rose.Command_Signatures.Help
       (Put      => Ada_Text_IO.Put,
        Put_Line => Ada_Text_IO.Put_Line);
   use Help;
   --  Help and version text, as the host's commands write it too
   --  (#1101).

   procedure Run_Command
     (Line         : String;
      All_Words    : Word_Array;
      All_Count    : Natural;
      Sudo         : String;
      Stage        : Natural := 0;
      Start_Before : access procedure (Started : out Boolean) := null;
      Job          : Job_Access := null;
      Place        : Surface_Place := In_Tile;
      Bound        : Petal.Command_Lines.Binding_Set :=
        Petal.Command_Lines.No_Bindings);
   --  Run the command that is word 1 of Line, with the arguments that are
   --  words 2 .. All_Count, less a redirection of its standard output:
   --  "> name" or ">> name", with or without the space, in words that
   --  are not quoted (#338). Sudo, Stage, Start_Before, Job, Place and
   --  Bound are as for Launch. Only the last stage of a pipeline can
   --  redirect its output.

   procedure Split
     (Line  : String;
      Words : out Word_Array;
      Count : out Natural)
      renames Petal.Command_Lines.Split;

   --------------------
   -- Abort_Pipeline --
   --------------------

   procedure Abort_Pipeline is
   begin
      Pipeline_Aborted := True;
      Pipeline_Completed := False;
      if Have_Pipeline_Bank then
         begin
            Pipeline_Bank.Destroy;
         exception
            when Invocation_Error =>
               null;
         end;
      end if;
   end Abort_Pipeline;

   -----------------------
   -- Add_Secure_Scheme --
   -----------------------

   procedure Add_Secure_Scheme is
      use all type Petal.Session.File_Lookup;
      Roots_Path : constant String := "//library/rose/core/roots.pem";
      Roots      : Rose.Capabilities.Capability;
      Result     : Petal.Session.File_Lookup;
   begin
      if Http_Cap = Rose.Capabilities.Null_Capability
        or else Hosts_Cap = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      --  The bundle's File interface is a Streams.Readable (ADR 0042),
      --  which each https transfer reads for itself. Petal's own cap is
      --  deleted with the session's other files: http keeps its own.

      Petal.Session.Find_File (Roots_Path, False, Roots, Result);
      if Result /= File_Found then
         return;
      end if;

      declare
         Web     : Rose.Interfaces.Network.Http.Client.Http_Client :=
           Rose.Interfaces.Network.Http.Client.From_Cap (Http_Cap);
         Names   : Rose.Interfaces.Network.Resolver.Client.Resolver_Client
           := Rose.Interfaces.Network.Resolver.Client.From_Cap
             (Resolver_Cap);
         Anchors : Rose.Interfaces.Streams.Readable.Client.Readable_Client
           := Rose.Interfaces.Streams.Readable.Client.From_Cap (Roots);
      begin
         declare
            Scheme : constant Rose.Interfaces.Files.Scheme
              .Scheme_Object'Class :=
                Web.Get_Secure_Scheme (Command_Launch.Hosts, Names, Anchors);
         begin
            Petal.Session.Add_Scheme ("https", Scheme.Scheme_Cap);
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;
   end Add_Secure_Scheme;

   --------------
   -- Can_Time --
   --------------

   function Can_Time return Boolean is
   begin
      return Accounting_Cap /= Rose.Capabilities.Null_Capability;
   end Can_Time;

   ----------------
   -- Cancel_Job --
   ----------------

   procedure Cancel_Job (Name : String) is
      Job : Job_Access := Find_Job (Name);
   begin
      if Job = null then
         Error ("cancel: there is no job " & Name);
      else
         End_Job (Job, "cancelled");
      end if;
   end Cancel_Job;

   ------------------
   -- Close_Reader --
   ------------------

   procedure Close_Reader (Pipe : Positive) is
   begin
      if Pipes (Pipe).Open and then not Pipes (Pipe).Closed then
         Pipes (Pipe).Closed := True;
         Petal.Pipes.Close_Reader (Pipes (Pipe).Id);
         Pipes (Pipe).Reader.Forget;
      end if;
   end Close_Reader;

   ------------------
   -- Collect_Jobs --
   ------------------

   procedure Collect_Jobs is
      Report : Job_End_Report;
      Found  : Boolean;
   begin
      loop
         Job_Ends.Get (Report, Found);
         exit when not Found;
         Handle_Job_End (Report);
      end loop;
   end Collect_Jobs;

   -------------
   -- End_Job --
   -------------

   procedure End_Job (Job : in out Job_Access; Report : String) is
   begin
      Ada_Text_IO.Put_Line (Job.Name (1 .. Job.Name_Length) & ": " & Report);

      --  Destroying the bank ends the job's commands, if they are still
      --  running, and frees what they had.

      begin
         Job.Bank.Destroy;
      exception
         when Invocation_Error =>
            null;
      end;
      Job.Bank.Close;

      for Cap of Job.Network (1 .. Job.Network_Count) loop
         Rose.System_Calls.Delete_Cap (Cap);
      end loop;
      Job.Network_Count := 0;

      Release_Grants_Of (Job.Held);
      Release_Bank_Of (Job.Held);
      Release_Surface_Of (Job.Held);
      Release_Observer_Of (Job.Held);

      --  A pipeline's stages, which the bank took with it, and its pipes.

      for Stage in 1 .. Job.Stage_Count loop
         if Job.Reader_Open (Stage) then
            Job.Readers (Stage).Forget;
            Job.Reader_Open (Stage) := False;
         end if;
         if Job.Pipes (Stage) /= Petal.Pipes.No_Pipe then
            Petal.Pipes.Discard (Job.Pipes (Stage));
            Job.Pipes (Stage) := Petal.Pipes.No_Pipe;
         end if;
         Release_Grants_Of (Job.Stage_Held (Stage));
         Release_Bank_Of (Job.Stage_Held (Stage));
         Release_Surface_Of (Job.Stage_Held (Stage));
         Release_Observer_Of (Job.Stage_Held (Stage));
      end loop;
      Forget_Stages (Job);

      Jobs.Delete (Job.Identifier);
      Free (Job);
   end End_Job;

   ---------------
   -- End_Stage --
   ---------------

   procedure End_Stage
     (Job     : in out Job_Access;
      Stage   : Positive;
      Status  : Rose.Words.Word;
      Message : String;
      Failed  : Boolean;
      Closed  : Boolean)
   is
      Completed : constant Boolean :=
        not Failed and then (Status = 0 or else Closed);
      --  A stage that failed only because the stage after it had ended,
      --  and closed its pipe, completed, as in the foreground (ADR 0055,
      --  section 4).
   begin
      Job.Stage_Ended (Stage) := True;

      if not Completed and then not Job.Failed then
         Job.Failed := True;
         declare
            Text : constant String :=
              (if Failed then "the launch call failed"
               elsif Message'Length > 0 then Message
               else "");
            Length : constant Natural :=
              Natural'Min (Text'Length, Max_Failure);
         begin
            Job.Failure (1 .. Length) :=
              Text (Text'First .. Text'First + Length - 1);
            Job.Failure_Length := Length;
         end;
      end if;

      --  What the stage had goes now, such as label's surface, as it
      --  does when a stage ends in the foreground.

      Release_Grants_Of (Job.Stage_Held (Stage));
      Release_Bank_Of (Job.Stage_Held (Stage));
      Release_Surface_Of (Job.Stage_Held (Stage));
      Release_Observer_Of (Job.Stage_Held (Stage));

      --  Nobody reads the pipe before the stage now: a write to it
      --  fails, and the stage before it stops if it is still writing.

      --  This can be petal's server task, which never calls a pipe of
      --  petal's own (Petal.Pipes).

      if Stage > 1 and then Job.Reader_Open (Stage - 1) then
         if Job.Pipes (Stage - 1) /= Petal.Pipes.No_Pipe then
            Petal.Pipes.Close_Reader (Job.Pipes (Stage - 1));
         end if;
         Job.Readers (Stage - 1).Forget;
         Job.Reader_Open (Stage - 1) := False;
      end if;

      if (for all S in 1 .. Job.Stage_Count => Job.Stage_Ended (S)) then
         if not Job.Failed then
            End_Job (Job, "completed");
         elsif Job.Failure_Length > 0 then
            End_Job (Job, "failed: "
                     & Job.Failure (1 .. Job.Failure_Length));
         else
            End_Job (Job, "failed");
         end if;
      end if;
   end End_Stage;

   -----------
   -- Error --
   -----------

   procedure Error (Message : String) is
   begin
      Ada_Text_IO.Put_Line ("petal: " & Message);
   end Error;

   --------------
   -- Find_Job --
   --------------

   function Find_Job (Name : String) return Job_Access is
   begin
      for Job of Jobs loop
         if Job.Name (1 .. Job.Name_Length) = Name then
            return Job;
         end if;
      end loop;
      return null;
   end Find_Job;

   -------------------
   -- Forget_Stages --
   -------------------

   procedure Forget_Stages (Job : Job_Access) is
   begin
      for Stage in Job.Stage_Ids'Range loop
         if Job.Stage_Ids (Stage) /= 0 then
            if Stage_Jobs.Contains (Job.Stage_Ids (Stage)) then
               Stage_Jobs.Delete (Job.Stage_Ids (Stage));
            end if;
            Job.Stage_Ids (Stage) := 0;
         end if;
      end loop;
   end Forget_Stages;

   --------------------
   -- Handle_Job_End --
   --------------------

   procedure Handle_Job_End (Report : Job_End_Report) is
      Position : Job_Maps.Cursor;
      Job      : Job_Access := null;
      Message  : String renames Report.Message (1 .. Report.Length);
   begin
      Position := Jobs.Find (Report.Identifier);
      if Job_Maps.Has_Element (Position) then
         Job := Job_Maps.Element (Position);
      end if;

      --  A stage of a pipeline that is a job (#1723).

      if Job = null then
         Position := Stage_Jobs.Find (Report.Identifier);
         if Job_Maps.Has_Element (Position) then
            Job := Job_Maps.Element (Position);
            for Stage in 1 .. Job.Stage_Count loop
               if Job.Stage_Ids (Stage) = Report.Identifier
                 and then not Job.Stage_Ended (Stage)
               then
                  End_Stage
                    (Job, Stage,
                     Status  => Report.Status,
                     Message => Message,
                     Failed  => Report.Failed,
                     Closed  => Report.Closed);
                  exit;
               end if;
            end loop;
         end if;
         return;
      end if;

      if Report.Failed then
         End_Job (Job, "failed: the launch call failed");
      elsif Report.Status = 0 then
         End_Job (Job, "completed");
      elsif Message'Length > 0 then
         End_Job (Job, "failed: " & Message);
      else
         End_Job (Job, "failed");
      end if;
   end Handle_Job_End;

   --------------
   -- Has_Jobs --
   --------------

   function Has_Jobs return Boolean is
   begin
      return not Jobs.Is_Empty;
   end Has_Jobs;

   -----------------
   -- Interrupted --
   -----------------

   function Interrupted return Boolean is (Line_Interrupted);

   --------------
   -- Job_Ends --
   --------------

   protected body Job_Ends is

      ---------
      -- Get --
      ---------

      procedure Get
        (Report : out Job_End_Report;
         Found  : out Boolean)
      is
      begin
         Found := Count > 0;
         if Found then
            Report := Reports (First);
            First := (if First = Max_Job_Ends then 1 else First + 1);
            Count := Count - 1;
         end if;
      end Get;

      ---------
      -- Put --
      ---------

      entry Put (Report : Job_End_Report)
        when Count < Max_Job_Ends
      is
      begin
         Reports ((First - 1 + Count) mod Max_Job_Ends + 1) := Report;
         Count := Count + 1;
      end Put;

   end Job_Ends;

   ------------
   -- Launch --
   ------------

   procedure Launch
     (Command_Name : String;
      Item         : Signature;
      Client       : in out Rose.Interfaces.Processes.Launch.Client
        .Launch_Client;
      Line         : String;
      Words        : Word_Array;
      Count        : Natural;
      Sudo         : String;
      Output       : Redirection;
      Stage        : Natural;
      Start_Before : access procedure (Started : out Boolean);
      Job          : Job_Access;
      Place        : Surface_Place;
      Bound        : Petal.Command_Lines.Binding_Set)
   is
      --  Slices of the command line keep its indices, so a slice of a
      --  word is also a slice of Line.

      Argument_Buffer : Storage_Array renames Argument_Buffers (Stage).Bytes;
      --  The buffer of this command's launch invocation.

      Is_Last   : constant Boolean := Stage = 0 or else Stage = Stage_Count;
      From_Pipe : constant Boolean := Stage > 1;
      To_Pipe   : constant Boolean := not Is_Last;
      --  Where the command is in a pipeline: its standard input is a pipe
      --  if a stage comes before it, and its standard output is a pipe if
      --  one comes after it.

      Input_Cap : Rose.Capabilities.Capability :=
        Rose.Standard_Streams.Standard_Input;
      --  The command's standard input: petal's own, which is not released
      --  (ADR 0011, section 3), or the reader of the pipe from the stage
      --  before it.

      Pipe_Input  : Stage_Stream;
      Pipe_Output : Stage_Stream;
      Console_Records : Stage_Stream;
      --  What the command reads from its input pipe, and writes to its
      --  output pipe.

      procedure Note
        (Stream : in out Stage_Stream;
         Kind   : Stream_Kind;
         Name   : String := "");
      --  The command reads or writes Kind, of the records Name.

      procedure Open_Pipe;
      --  Start the pipe to the next stage, and make Output_Cap its writer.

      procedure Join;
      --  Check that what the stage before writes can reach this command,
      --  and note what this one writes to the next (ADR 0013, section 5).
      --  Records to a command that reads text mark the pipe as adapted:
      --  the stage before starts a text adapter when it starts.

      Values       : Bound_Value_Array;
      View_Text    : String (1 .. 400);
      View_Length  : Natural := 0;
      --  The fields of the view that a command with a bound reads its
      --  records through, which petal finds in //system/views (#1343).
      File_Input   : Natural := 0;
      File_Id      : Interfaces.Unsigned_64 := 0;
      File_Result  : Petal.Session.List_Lookup :=
        Petal.Session.Not_Readable;
      --  The argument of a generic command's input of T, if it names a
      --  file, and the type id in the header of the list in the file
      --  (#1743).
      List_Words   : Word_Array;
      List_Count   : Natural := 0;
      Next_Index   : Positive := 2;
      Options_Done : Boolean := False;
      Failed       : Boolean := False;

      Held_Here : constant access Held_Resources :=
        (if Job = null then Held (Stage)'Access
         elsif Stage = 0 then Job.Held'Access
         else Job.Stage_Held (Stage)'Access);
      H         : Held_Resources renames Held_Here.all;
      --  What petal gets for the command, and releases when it ends: in
      --  Held for a command that petal waits for, and in the job's record
      --  for a background job, whose outlast this call (#142), with one
      --  for each stage of a pipeline (#1723).

      Grants          : Grant_Word_Array renames H.Grants;
      Granted_Caps    : Grant_Cap_Array renames H.Granted_Caps;
      Grant_Count     : Natural renames H.Grant_Count;
      Command_Surface : Rose.Interfaces.Screens.Surface.Client
        .Surface_Client renames H.Surface;
      Have_Surface    : Boolean renames H.Have_Surface;
      Command_Bank    : Rose.Interfaces.Storage.Bank.Client.Bank_Client
        renames H.Bank;
      Have_Bank       : Boolean renames H.Have_Bank;
      Command_Observers : Observer_Clients renames H.Observers;
      Have_Observer   : Scope_Flags renames H.Have_Observer;
      Command_Tracers : Tracer_Clients renames H.Tracers;
      Have_Tracer     : Scope_Flags renames H.Have_Tracer;

      Gave_Console : Boolean := False;
      --  The command has the Console role.

      Bound_Caps : Rose.Capabilities.Capability_Array
        (1 .. Petal.Command_Lines.Max_Bindings) :=
          (others => Rose.Capabilities.Null_Capability);
      --  The cap that the command of each of Bound gave (#2228).

      function Binding_Of
        (Role : Role_Cap_Record;
         From : Positive := 1)
         return Natural
      is (if From > Bound.Count then 0
          elsif Petal.Command_Lines.Names_Role
                  (Line (Bound.Items (From).Role.First
                         .. Bound.Items (From).Role.Last),
                   Value (Item, Role.Name))
          then From
          else Binding_Of (Role, From + 1));
      --  The number of the binding of Bound, from From on, that gives
      --  Role, or 0 if none does.

      Serving     : constant Natural :=
        Result_Of (Item, "Commands.Interpreter");
      Result_Caps : constant Natural :=
        (if Serving = 0 then 0 else Item.Results (Serving).Cap_Index + 1);
      --  The result that is the interpreter the command serves, if it
      --  serves one, and how many caps its reply has (#1632).

      Output_Writer : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      --  For an output that the command passes on to another process, the
      --  Writer interface of where it goes (#1632).

      Output_Cap   : Rose.Capabilities.Capability :=
        Rose.Standard_Streams.Standard_Output;
      --  The command's standard output: petal's own, or the writer on the
      --  file it is redirected to.

      Wants_Render : Boolean := False;
      Render       : Petal.Adapters.Adapter_Id := Petal.Adapters.No_Adapter;
      --  A command whose records reach the console writes them to a text
      --  adapter of petal's own, which shows them as a table (ADR 0049,
      --  section 6; #1217, #1969).

      Target       : Redirection := Output;
      --  Where standard output goes: Output, or the file given for an
      --  argument that defaults to Standard_Output, which is written as
      --  "> FILE" is (#1226).

      function Word_Text (Index : Positive) return String
      is (Line (Words (Index).First .. Words (Index).Last));

      function Argument_Name (Index : Positive) return String
      is (Item.Text (Item.Arguments (Index).Name.First
                     .. Item.Arguments (Index).Name.Last));

      function Find_Named (Name : String) return Natural;
      function Find_Short (Name : Character) return Natural;
      function Next_Positional return Natural;

      procedure Bind_List
        (Index        : Positive;
         Text         : String;
         From_Current : Boolean);
      --  Bind Text to argument Index, whose type is a list of interfaces
      --  (ADR 0012, section 6). Petal looks a file up once, at the most it
      --  can get, and then passes the last interface of the list that
      --  what it got can be, with its selector. A directory gets the
      --  widest view that the list accepts and petal holds: writable,
      --  fixed, which a writable directory narrows to, or read-only
      --  (#1453). A list of directories that isn't given, From_Current, is
      --  the current directory.

      procedure Fail (Message : String);

      function New_Command_Bank return Rose.Capabilities.Capability;
      --  Make Command_Bank, and return its cap, or the null cap if petal
      --  has no bank, or can't make one below it.

      function New_Command_Observer
        (Scope  : Observer_Scope;
         Tracer : Boolean := False)
         return Rose.Capabilities.Capability;
      --  Ask observe for Command_Observers (Scope), an observer of petal's
      --  own bank or of the user's, and return its cap, or, if Tracer,
      --  for Command_Tracers (Scope), a tracer of the same scope (ADR
      --  0083, section 2). Fail if petal has no Observing, or no bank or
      --  User, or observe gives none.

      function New_Command_Surface return Rose.Capabilities.Capability;
      --  Ask the console for Command_Surface, and return its cap, or the
      --  null cap if the console has no display server. Fail if the
      --  console opens none.

      procedure Release_Command_Bank;
      --  Destroy Command_Bank, if the command was given one, and delete
      --  petal's caps to it.

      procedure Release_Command_Observer;
      --  Release the command's observers and tracers, if it was given
      --  any, and delete petal's caps to them.

      procedure Release_Command_Surface;
      --  Release Command_Surface, if the command was given one, and
      --  delete petal's caps to it. The command may have released it
      --  already, which makes the release fail.

      procedure Release_Grants;
      --  Tell the broker that the command has finished, so that it revokes
      --  the grants, and delete petal's copies of their caps.

      procedure Bind_Network
        (Index   : Positive;
         Text    : String;
         Service : Boolean);
      --  Bind Text to argument Index, an in Network.Host, or if Service
      --  is True an in Network.Service, whose word is HOST:PORT. HOST is
      --  an address, which the network's Remote_Hosts gives a Host for,
      --  or else a name, which dns's Resolver gives one for (#300).

      procedure Release_Network;
      --  Delete the caps that Bind_Network got for the command.

      procedure Start_Render;
      --  Start the console's text adapter, and make Output_Cap its Write
      --  cap, as a command's standard output is. Fail if it can't.

      function Table_Columns return String;
      --  The default columns of the records that reach the console, from
      --  //system/views, or "" for every field (#1403). The table shows
      --  them unless a pipeline's last word, columns, names others.

      procedure End_Render;
      --  If the console's adapter was started: end it, which shows the
      --  table.

      procedure Request_Role
        (Role : Role_Cap_Record;
         Cap  : out Rose.Capabilities.Capability);
      --  Ask the rights broker for the authority of the categorised Role,
      --  with sudo if the user named a category that covers it. Fail if
      --  the broker refuses.

      procedure Set_Value
        (Index     : Positive;
         Text      : String;
         Where     : Slice;
         From_Line : Boolean);
      --  Bind Text, which is at Where in the command line or in the
      --  signature's text, to argument Index.

      procedure Warn_Unneeded;
      --  Warn about each category that sudo named, and the command does
      --  not need. The command still runs.

      ---------------
      -- Bind_List --
      ---------------

      procedure Bind_List
        (Index        : Positive;
         Text         : String;
         From_Current : Boolean)
      is
         use all type Petal.Session.File_Lookup;
         use all type Petal.Session.Version_Lookup;
         Argument : Argument_Record renames Item.Arguments (Index);
         Value    : Bound_Value renames Values (Index);
         Forms    : constant Natural := Argument.Accept_Count;
         Files    : constant Boolean :=
           (for all Form in 0 .. Forms =>
              Kind_Of (Item, Argument, Form)
                in File_Kind | Writable_File_Kind | Transactional_File_Kind);
         Folders  : constant Boolean :=
           (for all Form in 0 .. Forms =>
              Kind_Of (Item, Argument, Form)
                in Directory_Kind | Fixed_Directory_Kind
                 | Writable_Directory_Kind);

         procedure Choose (Form : Natural; Cap : Rose.Capabilities.Capability);
         --  Pass interface Form of the list, with Cap.

         ------------
         -- Choose --
         ------------

         procedure Choose
           (Form : Natural;
            Cap  : Rose.Capabilities.Capability)
         is
         begin
            Value.Cap := Cap;
            Value.Selector := Rose.Words.Word (Form);
         end Choose;

      begin
         if Files then

            --  The file, as writable as the directory will give it, and
            --  then read-only if it won't.

            declare
               Writable_Cap : Rose.Capabilities.Capability;
               Read_Cap     : Rose.Capabilities.Capability :=
                 Rose.Capabilities.Null_Capability;
               Writable     : Petal.Session.File_Lookup;
               Readable     : Petal.Session.File_Lookup := No_Such_File;
               Version      : Petal.Session.Version_Lookup;
            begin
               Petal.Session.Find_File (Text, True, Writable_Cap, Writable);
               case Writable is
                  when Bad_Path =>
                     Fail (Petal.Session.Path_Error);
                     return;
                  when Not_A_File =>
                     Fail ("'" & Text & "' is not a file");
                     return;
                  when File_Found =>
                     null;
                  when No_Such_File =>
                     Petal.Session.Find_File
                       (Text, False, Read_Cap, Readable);
               end case;

               --  The last interface that the file can be. A version can
               --  be made of a writable file, or of a new one in a
               --  directory that petal can write, which New_Version makes.

               for Form in reverse 0 .. Forms loop
                  case Kind_Of (Item, Argument, Form) is
                     when Transactional_File_Kind =>
                        if Readable /= File_Found then
                           declare
                              Cap : Rose.Capabilities.Capability;
                           begin
                              Petal.Session.New_Version (Text, Cap, Version);
                              if Version = Version_Made then
                                 Choose (Form, Cap);
                                 return;
                              end if;
                           end;
                        end if;
                     when Writable_File_Kind =>
                        if Writable = File_Found then
                           Choose (Form, Writable_Cap);
                           return;
                        end if;
                     when File_Kind =>
                        if Readable = File_Found then
                           Choose (Form, Read_Cap);
                           return;
                        elsif Writable = File_Found then
                           declare
                              Cap    : Rose.Capabilities.Capability;
                              Result : Petal.Session.File_Lookup;
                           begin
                              Petal.Session.Find_File
                                (Text, False, Cap, Result);
                              if Result = File_Found then
                                 Choose (Form, Cap);
                                 return;
                              end if;
                           end;
                        end if;
                     when others =>
                        null;
                  end case;
               end loop;

               Fail
                 (if Writable /= File_Found and then Readable /= File_Found
                  then "no file named '" & Text & "'"
                       & Petal.Session.Case_Hint (Text)
                  else "cannot write '" & Text & "'");
            end;

         elsif Folders then

            --  The directory, at the widest view that the list accepts
            --  and petal holds, tried from the widest down: writable if
            --  petal holds it writable, then fixed, which petal has of a
            --  writable directory as well as a fixed one, then read-only
            --  (#1453). A list without the wider views starts lower.

            declare
               use Petal.Session;
               Found : Boolean := False;
            begin
               for View in reverse Directory_View loop
                  declare
                     Kind : constant Interface_Kind :=
                       (case View is
                           when Writable_View  => Writable_Directory_Kind,
                           when Fixed_View     => Fixed_Directory_Kind,
                           when Read_Only_View => Directory_Kind);
                     Cap  : Rose.Capabilities.Capability;
                  begin
                     for Form in reverse 0 .. Forms loop
                        if Kind_Of (Item, Argument, Form) = Kind then
                           if From_Current then
                              Current_Grant (View, Cap, Found);
                           else
                              Find_Grant (Text, View, Cap, Found);
                           end if;
                           if Found then
                              Choose (Form, Cap);
                              return;
                           end if;
                           exit;
                        end if;
                     end loop;
                  end;
               end loop;

               --  Path_Error says why the last, narrowest, lookup failed:
               --  "can't be written" if the list accepts only writable
               --  directories, and the path is fixed, and "is read-only"
               --  if it accepts no Directory, and the path is in an
               --  archive.

               Fail (if From_Current and then Current_Directory_Name = ""
                     then "missing argument " & Argument_Name (Index)
                     else Path_Error);
            end;

         else
            Fail ("cannot bind " & Argument_Name (Index)
                  & ": a list of interfaces can only be files (File,"
                  & " Writable_File, Transactional_Writable_File) or"
                  & " directories (Directory, Fixed_Directory,"
                  & " Writable_Directory)");
         end if;
      end Bind_List;

      ------------------
      -- Bind_Network --
      ------------------

      procedure Bind_Network
        (Index   : Positive;
         Text    : String;
         Service : Boolean)
      is
         Value     : Bound_Value renames Values (Index);
         Separator : Natural := 0;
         Port      : Natural := 0;
      begin
         if Hosts_Cap = Rose.Capabilities.Null_Capability then
            Fail ("petal has no network to find '" & Text & "' on");
            return;
         end if;

         if Service then
            for I in reverse Text'Range loop
               if Text (I) = ':' then
                  Separator := I;
                  exit;
               end if;
            end loop;
            if Separator = 0 or else Separator = Text'First
              or else Separator = Text'Last
              or else Text'Last - Separator > 5
            then
               Fail ("invalid service '" & Text & "' for "
                     & Argument_Name (Index) & ": HOST:PORT");
               return;
            end if;
            for Ch of Text (Separator + 1 .. Text'Last) loop
               if Ch not in '0' .. '9' then
                  Fail ("invalid port in '" & Text & "' for "
                        & Argument_Name (Index));
                  return;
               end if;
               Port := Port * 10 + Character'Pos (Ch) - 48;
            end loop;
         else
            Separator := Text'Last + 1;
         end if;

         declare
            Address  : String renames Text (Text'First .. Separator - 1);
            Host_Cap : Rose.Capabilities.Capability :=
              Rose.Capabilities.Null_Capability;
         begin
            begin
               declare
                  Found : Rose.Interfaces.Network.Host.Host_Object'Class :=
                    Hosts.Get_Host (Address);
               begin
                  Host_Cap := Found.Host_Cap;
               end;
            exception
               when Invocation_Error =>

                  --  Not an address in the set: a name, perhaps.

                  if Resolver_Cap = Rose.Capabilities.Null_Capability then
                     raise;
                  end if;

                  declare
                     Found : Rose.Interfaces.Network.Host.Host_Object'Class
                       := Resolver.Resolve (Address);
                  begin
                     Host_Cap := Found.Host_Cap;
                  end;
            end;

            if not Service then
               Value.Cap := Host_Cap;
               Value.Network := True;
               return;
            end if;

            declare
               Host : Rose.Interfaces.Network.Host.Client.Host_Client :=
                 Rose.Interfaces.Network.Host.Client.From_Cap (Host_Cap);
            begin
               begin
                  declare
                     Found : Rose.Interfaces.Network.Service
                       .Service_Object'Class := Host.Get_Service (Port);
                  begin
                     Value.Cap := Found.Service_Cap;
                     Value.Network := True;
                  end;
               exception
                  when Invocation_Error =>
                     Fail ("no service '" & Text & "'");
               end;
               Rose.Interfaces.Network.Host.Client.Close (Host);
            end;
         exception
            when Invocation_Error =>
               Fail ("no host '" & Address & "'");
         end;
      end Bind_Network;

      ----------------
      -- End_Render --
      ----------------

      procedure End_Render is
         Closed : Boolean;
      begin
         if Render = Petal.Adapters.No_Adapter then
            return;
         end if;
         Petal.Adapters.Finish (Render, Closed);
         Render := Petal.Adapters.No_Adapter;
         if Closed then
            Error ("failed to show the records");
         end if;
      end End_Render;

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         if not Failed then
            Error (Command_Name & ": " & Message);
            Failed := True;
         end if;
      end Fail;

      ----------------
      -- Find_Named --
      ----------------

      function Find_Named (Name : String) return Natural is
      begin
         for I in 1 .. Item.Argument_Count loop
            if Same_Name (Item, Item.Arguments (I), Name)
              and then not Item.Arguments (I).Is_View
            then
               return I;
            end if;
         end loop;
         return 0;
      end Find_Named;

      ----------------
      -- Find_Short --
      ----------------

      function Find_Short (Name : Character) return Natural is
      begin
         for I in 1 .. Item.Argument_Count loop
            if Item.Arguments (I).Short_Name = Name then
               return I;
            end if;
         end loop;
         return 0;
      end Find_Short;

      ----------
      -- Join --
      ----------

      procedure Join is
         Before : Stage_Stream renames Stage_Outputs (Stage - 1);
         Written : constant String :=
           (if Before.Kind = Record_Stream
            then Before.Name (1 .. Before.Length) else "");
         Read    : constant String :=
           (if Pipe_Input.Kind = Record_Stream
            then Pipe_Input.Name (1 .. Pipe_Input.Length) else "");
      begin
         if Before.Kind = No_Stream or else Pipe_Input.Kind = No_Stream then

            --  One side doesn't use the pipe: nothing goes through it.

            null;

         elsif Pipe_Input.Kind = Any_Record then

            --  A generic command reads the records of the stage before it,
            --  and writes them too (idle#142).

            if Before.Kind = Text_Stream then
               Fail ("reads records, and the command before it writes"
                     & " text");
            elsif Pipe_Output.Kind = Any_Record then
               Pipe_Output := Before;
            end if;

         elsif Before.Kind = Any_Record then

            --  The adapter reads the record type from the list itself.

            if Pipe_Input.Kind = Text_Stream then
               Pipes (Stage - 1).Adapted := True;
            end if;

         else
            declare
               use all type Petal.Stream_Types.Connection;
            begin
               case Petal.Stream_Types.Connect (Written, Read) is
                  when Direct =>
                     null;
                  when Text_Adapter =>
                     Pipes (Stage - 1).Adapted := True;
                  when Refused =>
                     Fail ("reads " & Read & " records, and the command"
                           & " before it writes text");
                  when View_Mapping =>
                     Fail ("reads " & Read & " records, and the command"
                           & " before it writes " & Written & " records,"
                           & " which petal can't map yet");
               end case;
            end;
         end if;
      end Join;

      ----------------------
      -- New_Command_Bank --
      ----------------------

      function New_Command_Bank return Rose.Capabilities.Capability is
      begin
         if Rose.System_Calls.Own_Bank.Cap = Rose.Capabilities.Null_Capability
         then
            return Rose.Capabilities.Null_Capability;
         end if;

         if not Own_Bank_Open then
            Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
            Own_Bank_Open := True;
         end if;

         declare
            Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Own_Bank.Create_Sub_Bank (0, 0);
         begin
            if Sub.Bank_Cap = Rose.Capabilities.Null_Capability then
               return Rose.Capabilities.Null_Capability;
            end if;
            Command_Bank.Open (Sub.Bank_Cap);
         end;
         Have_Bank := True;
         return Command_Bank.Bank_Cap;
      exception
         when Invocation_Error =>
            return Rose.Capabilities.Null_Capability;
      end New_Command_Bank;

      --------------------------
      -- New_Command_Observer --
      --------------------------

      function New_Command_Observer
        (Scope  : Observer_Scope;
         Tracer : Boolean := False)
         return Rose.Capabilities.Capability
      is

         function Observe return Boolean;
         --  Open Command_Observers (Scope) with observe's observer for
         --  the scope's token, or Command_Tracers (Scope) with its tracer
         --  if Tracer, or return False if observe refuses: the token
         --  names no bank since a restore, or observe has no room.

         function Token return Rose.Words.Word_64;
         --  Ask the scope's bank for its token: petal's own bank, or the
         --  user's, through the session's User.

         -------------
         -- Observe --
         -------------

         function Observe return Boolean is
         begin
            if Tracer then
               declare
                  Found : Rose.Interfaces.Processes.Tracer
                    .Tracer_Object'Class :=
                      Observing.Trace (Observer_Tokens (Scope));
               begin
                  Rose.Interfaces.Processes.Tracer.Client.Open
                    (Command_Tracers (Scope), Found.Tracer_Cap);
               end;
            else
               declare
                  Found : Rose.Interfaces.Processes.Observer
                    .Observer_Object'Class :=
                      Observing.Observe (Observer_Tokens (Scope));
               begin
                  Rose.Interfaces.Processes.Observer.Client.Open
                    (Command_Observers (Scope), Found.Observer_Cap);
               end;
            end if;
            return True;
         exception
            when Invocation_Error =>
               return False;
         end Observe;

         -----------
         -- Token --
         -----------

         function Token return Rose.Words.Word_64 is
         begin
            case Scope is
               when Session_Scope =>
                  if not Own_Bank_Open then
                     Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
                     Own_Bank_Open := True;
                  end if;
                  return Own_Bank.Observer_Token;
               when User_Scope =>
                  if not Session_User_Open then
                     Rose.Interfaces.Users.User.Client.Open
                       (Session_User, Petal.Session.User_Cap);
                     Session_User_Open := True;
                  end if;
                  return Session_User.Observer_Token;
            end case;
         end Token;

         Opened : Boolean := False;

      begin
         if Observing_Cap = Rose.Capabilities.Null_Capability
           or else (case Scope is
                       when Session_Scope =>
                          Rose.System_Calls.Own_Bank.Cap
                            = Rose.Capabilities.Null_Capability,
                       when User_Scope    =>
                          Petal.Session.User_Cap
                            = Rose.Capabilities.Null_Capability)
         then
            Fail (if Tracer then "petal has no tracer to give the command"
                  else "petal has no observer to give the command");
            return Rose.Capabilities.Null_Capability;
         end if;

         if Have_Token (Scope) then
            Opened := Observe;
         end if;

         if not Opened then
            Observer_Tokens (Scope) := Token;
            Have_Token (Scope) := True;
            Opened := Observe;
         end if;

         if not Opened then
            Fail (if Tracer
                  then "observe gave petal no tracer for the command"
                  else "observe gave petal no observer for the command");
            return Rose.Capabilities.Null_Capability;
         end if;

         if Tracer then
            Have_Tracer (Scope) := True;
            return Rose.Interfaces.Processes.Tracer.Client.Get_Interface_Cap
              (Command_Tracers (Scope));
         end if;

         Have_Observer (Scope) := True;
         return Rose.Interfaces.Processes.Observer.Client.Get_Interface_Cap
           (Command_Observers (Scope));
      exception
         when Invocation_Error =>
            Fail ((case Scope is
                      when Session_Scope =>
                         "petal's bank gave no token to observe it with",
                      when User_Scope    =>
                         "the user gave no token to observe it with"));
            return Rose.Capabilities.Null_Capability;
      end New_Command_Observer;

      -------------------------
      -- New_Command_Surface --
      -------------------------

      function New_Command_Surface return Rose.Capabilities.Capability is
      begin
         if Windows_Cap = Rose.Capabilities.Null_Capability then

            --  A command in a tile says that there is no display server
            --  itself; one in the toolbar isn't run (ADR 0058, section
            --  7).

            if Place.In_Toolbar then
               Fail ("no toolbar: there is no display server");
            end if;
            return Rose.Capabilities.Null_Capability;
         end if;

         if Place.In_Toolbar then
            declare
               Surface : Rose.Interfaces.Screens.Surface.Surface_Object'Class
                 := Opener.Open_Toolbar_Surface (Place.Width, Place.At_End);
            begin
               Rose.Interfaces.Screens.Surface.Client.Open
                 (Command_Surface, Surface.Surface_Cap);
            end;
         else
            declare
               Surface : Rose.Interfaces.Screens.Surface.Surface_Object'Class
                 := Opener.Open_Surface;
            begin
               Rose.Interfaces.Screens.Surface.Client.Open
                 (Command_Surface, Surface.Surface_Cap);
            end;
         end if;
         Have_Surface := True;
         return Rose.Interfaces.Screens.Surface.Client.Get_Interface_Cap
           (Command_Surface);
      exception
         when Invocation_Error =>
            if Place.In_Toolbar then
               Fail ("no toolbar surface opened: the console isn't on the "
                     & "display server, the toolbar hasn't room for"
                     & Rose.Words.Word'Image (Place.Width)
                     & " pixels, or the session has too many windows");
            else
               Fail ("no window opened: the console isn't on the display "
                     & "server, or the session has too many windows");
            end if;
            return Rose.Capabilities.Null_Capability;
      end New_Command_Surface;

      ---------------------
      -- Next_Positional --
      ---------------------

      function Next_Positional return Natural is
      begin
         for I in 1 .. Item.Argument_Count loop
            if Item.Arguments (I).Short_Name = ' '
              and then not Item.Arguments (I).Is_View
              and then (not Values (I).Is_Set
                        or else Item.Arguments (I).Of_Type
                                  = String_List_Type)
            then
               return I;
            end if;
         end loop;
         return 0;
      end Next_Positional;

      ----------
      -- Note --
      ----------

      procedure Note
        (Stream : in out Stage_Stream;
         Kind   : Stream_Kind;
         Name   : String := "")
      is
      begin
         Stream.Kind := Kind;
         Stream.Has_Id := False;
         Stream.Length := Natural'Min (Name'Length, Max_Record_Name);
         Stream.Name (1 .. Stream.Length) :=
           Name (Name'First .. Name'First + Stream.Length - 1);
      end Note;

      ---------------
      -- Open_Pipe --
      ---------------

      procedure Open_Pipe is
         Write_Cap     : Rose.Capabilities.Capability;
         Write_Release : Rose.Capabilities.Capability;
         Read_Cap      : Rose.Capabilities.Capability;
         Read_Release  : Rose.Capabilities.Capability;
      begin
         --  Petal serves the pipe itself (#2054).

         Petal.Pipes.Create
           (Pipes (Stage).Id, Write_Cap, Write_Release, Read_Cap,
            Read_Release);
         if Pipes (Stage).Id = Petal.Pipes.No_Pipe then
            Fail ("petal has too many pipes open");
            return;
         end if;

         Pipes (Stage).Writer.Open_Cap_Set
           (Write => Write_Cap, Release => Write_Release);
         Pipes (Stage).Reader.Open_Cap_Set
           (Read => Read_Cap, Release => Read_Release);
         Pipes (Stage).Open := True;
         Pipes (Stage).Closed := False;
         Pipes (Stage).Writer_Moved := False;
         Pipes (Stage).Adapted := False;
         Pipes (Stage).Adapter_Open := False;
         Output_Cap := Pipes (Stage).Writer.Get_Write_Cap;
      exception
         when Invocation_Error =>
            if not Pipes (Stage).Open
              and then Pipes (Stage).Id /= Petal.Pipes.No_Pipe
            then
               Petal.Pipes.Discard (Pipes (Stage).Id);
               Pipes (Stage).Id := Petal.Pipes.No_Pipe;
            end if;
            Fail ("petal can't start a pipe");
      end Open_Pipe;

      --------------------------
      -- Release_Command_Bank --
      --------------------------

      procedure Release_Command_Bank is
      begin
         Release_Bank_Of (H);
      end Release_Command_Bank;

      ------------------------------
      -- Release_Command_Observer --
      ------------------------------

      procedure Release_Command_Observer is
      begin
         Release_Observer_Of (H);
      end Release_Command_Observer;

      -----------------------------
      -- Release_Command_Surface --
      -----------------------------

      procedure Release_Command_Surface is
      begin
         Release_Surface_Of (H);
      end Release_Command_Surface;

      --------------------
      -- Release_Grants --
      --------------------

      procedure Release_Grants is
      begin
         Release_Grants_Of (H);
      end Release_Grants;

      ---------------------
      -- Release_Network --
      ---------------------

      procedure Release_Network is
      begin
         for Value of Values loop
            if Value.Network then
               Rose.System_Calls.Delete_Cap (Value.Cap);
               Value.Network := False;
            end if;
         end loop;
      end Release_Network;

      ------------------
      -- Request_Role --
      ------------------

      procedure Request_Role
        (Role : Role_Cap_Record;
         Cap  : out Rose.Capabilities.Capability)
      is
         Category : constant String := Value (Item, Role.Category);
         Named    : constant Boolean :=
           Petal.Privileges.Covered (Sudo, Category);
         User     : Rose.Interfaces.Users.User.Client.User_Client;
         --  A client of the session's User cap, which is not closed.
         Grant    : Rose.Words.Word;
      begin
         Cap := Rose.Capabilities.Null_Capability;
         if Rights_Cap = Rose.Capabilities.Null_Capability
           or else Petal.Session.User_Cap = Rose.Capabilities.Null_Capability
         then
            Fail ("petal has no rights broker to ask for " & Category);
            return;
         end if;

         Rose.Interfaces.Users.User.Client.Open (User, Petal.Session.User_Cap);
         begin
            Rights.Request
              (User, Value (Item, Role.Name),
               (if Named then 1 else 0), Grant, Cap);
         exception
            when Invocation_Error =>
               Cap := Rose.Capabilities.Null_Capability;
         end;

         if Cap = Rose.Capabilities.Null_Capability then
            Fail ((if Named then "not allowed to have " & Category
                   else "needs elevation (" & Category & ")"));
         else
            Grant_Count := Grant_Count + 1;
            Grants (Grant_Count) := Grant;
            Granted_Caps (Grant_Count) := Cap;
         end if;
      end Request_Role;

      ---------------
      -- Set_Value --
      ---------------

      procedure Set_Value
        (Index     : Positive;
         Text      : String;
         Where     : Slice;
         From_Line : Boolean)
      is
         Argument : Argument_Record renames Item.Arguments (Index);
         Value    : Bound_Value renames Values (Index);
      begin
         Value.Is_Set := True;
         case Argument.Of_Type is
            when Boolean_Type =>
               if Lower (Text) = "true" then
                  Value.Word := 1;
               elsif Lower (Text) = "false" then
                  Value.Word := 0;
               else
                  Fail ("invalid value '" & Text & "' for "
                        & Argument_Name (Index) & ": True or False");
               end if;
            when Natural_Type | Positive_Type =>
               declare
                  Number : Rose.Words.Word := 0;
               begin
                  if Text'Length = 0 or else Text'Length > 9 then
                     Fail ("invalid number '" & Text & "' for "
                           & Argument_Name (Index));
                     return;
                  end if;
                  for Ch of Text loop
                     if Ch not in '0' .. '9' then
                        Fail ("invalid number '" & Text & "' for "
                              & Argument_Name (Index));
                        return;
                     end if;
                     Number := Number * 10 + Character'Pos (Ch) - 48;
                  end loop;
                  if Argument.Of_Type = Positive_Type and then Number = 0
                  then
                     Fail (Argument_Name (Index) & " must be positive");
                  end if;
                  Value.Word := Number;
               end;
            when String_Type =>
               Value.From_Line := From_Line;
               Value.Text := Where;
            when String_List_Type =>
               if List_Count < Max_Words then
                  List_Count := List_Count + 1;
                  List_Words (List_Count) := Where;
               end if;
            when Interface_Type =>
               if Is_Network_Argument (Item, Argument, "Network.Host") then
                  Bind_Network (Index, Text, Service => False);
               elsif Is_Network_Argument (Item, Argument, "Network.Service")
               then
                  Bind_Network (Index, Text, Service => True);
               elsif Argument.Accept_Count > 0 then
                  Bind_List (Index, Text, From_Current => False);
               elsif Is_In_Directory (Item, Argument) then
                  declare
                     Found : Boolean;
                  begin
                     Petal.Session.Find_Grant
                       (Text, View_Of (Item, Argument), Value.Cap, Found);
                     if not Found then
                        Fail (Petal.Session.Path_Error);
                     end if;
                  end;
               elsif Is_Removable (Item, Argument) then

                  --  A path: an object of petal's, whose Remove deletes
                  --  the file from its directory (ADR 0057, section 8).
                  --  Petal refuses a path that names nothing to remove,
                  --  since it has the word to name.

                  if Petal.Session.Has_Scheme (Text) then
                     Fail ("'" & Text & "': petal cannot remove a URL yet");
                  else
                     declare
                        Found : Boolean;
                     begin
                        Petal.Removals.Find (Text, Value.Cap, Found);
                        if not Found then
                           Fail (Petal.Removals.Error);
                        end if;
                     end;
                  end if;
               elsif Is_Interpreter_Argument (Item, Argument) then

                  --  The command that serves the interpreter is launched
                  --  once every word is bound (#1632).

                  Value.Interpreter := True;
                  Value.Text := Where;
                  Value.From_Line := From_Line;
               elsif Is_Output_Stream (Item, Argument) then

                  --  The file is written as "> FILE" is, after the
                  --  arguments are bound (#1226).

                  Value.Text := Where;
                  Value.From_Line := From_Line;
               elsif Is_Input_Stream (Item, Argument) then
                  declare
                     use all type Petal.Session.File_Lookup;
                     Result : Petal.Session.File_Lookup;
                  begin
                     if From_Line then
                        Value.Path := Where;
                     end if;
                     Petal.Session.Open_Reader (Text, Value.Cap, Result);
                     case Result is
                        when File_Found =>
                           null;
                        when No_Such_File =>
                           Fail ("no file named '" & Text & "'"
                                 & Petal.Session.Case_Hint (Text));
                        when Not_A_File =>
                           Fail ("'" & Text & "' is not a file");
                        when Bad_Path =>
                           Fail (Petal.Session.Path_Error);
                     end case;
                  end;
               elsif Is_In_File (Item, Argument)
                 or else Is_Writable_File (Item, Argument)
               then
                  declare
                     use all type Petal.Session.File_Lookup;
                     Result : Petal.Session.File_Lookup;
                  begin
                     if From_Line then
                        Value.Path := Where;
                     end if;
                     Petal.Session.Find_File
                       (Text, Is_Writable_File (Item, Argument), Value.Cap,
                        Result);
                     case Result is
                        when File_Found =>
                           null;
                        when No_Such_File =>
                           Fail ("no file named '" & Text & "'"
                                 & Petal.Session.Case_Hint (Text));
                        when Not_A_File =>
                           Fail ("'" & Text & "' is not a file");
                        when Bad_Path =>
                           Fail (Petal.Session.Path_Error);
                     end case;
                  end;
               elsif Is_Transactional_File (Item, Argument)
                 and then Petal.Session.Has_Scheme (Text)
               then

                  --  A URL as the target (ADR 0057, section 7): a target
                  --  opened on what the scheme resolves it to. A URL that
                  --  ends in "/" names a file in it, after the source, once
                  --  every word is bound, as a directory does (#1384).

                  if Text (Text'Last) = '/' and then From_Line then
                     Value.Into_Directory := True;
                     Value.Path := Where;
                  elsif not Is_URL_Target (Item, Argument) then
                     Fail ("'" & Text & "': names something to read, not a"
                           & " file");
                  else
                     declare
                        use all type Petal.Session.Version_Lookup;
                        Result : Petal.Session.Version_Lookup;
                     begin
                        Petal.Session.Open_Target (Text, Value.Cap, Result);
                        if Result /= Version_Made then
                           Fail (Petal.Session.Path_Error);
                        end if;
                     end;
                  end if;
               elsif Is_Transactional_File (Item, Argument) then
                  declare
                     use all type Petal.Session.Version_Lookup;
                     Result : Petal.Session.Version_Lookup;
                  begin
                     Petal.Session.New_Version (Text, Value.Cap, Result);
                     case Result is
                        when Version_Made =>
                           null;
                        when Not_A_Version_File =>

                           --  A directory: the version is made in it, and
                           --  named once every word is bound (#1384).

                           declare
                              Grant : Rose.Capabilities.Capability;
                              Found : Boolean;
                           begin
                              Petal.Session.Find_Grant
                                (Text, Petal.Session.Read_Only_View, Grant,
                                 Found);
                              if Found and then From_Line then
                                 Value.Into_Directory := True;
                                 Value.Path := Where;
                              else
                                 Fail ("'" & Text & "' is not a file");
                              end if;
                           end;
                        when No_Version | Record_File | Appending_Records =>
                           Fail ("cannot write '" & Text & "'");
                        when Bad_Path =>
                           Fail (Petal.Session.Path_Error);
                     end case;
                  end;
               else
                  Fail ("cannot bind " & Argument_Name (Index)
                        & ": only in Directory, in Writable_Directory, in"
                        & " File, in Writable_File, in"
                        & " Transactional_Writable_File, in Network.Host,"
                        & " in Network.Service, in Common.Removable and in"
                        & " Reader arguments are supported");
               end if;
         end case;
      end Set_Value;

      ------------------
      -- Start_Render --
      ------------------

      procedure Start_Render is
         Now       : Interfaces.Integer_64 := Petal.Adapters.No_Now;
         Zone_Cap  : constant Rose.Capabilities.Capability :=
           Petal.Zones.Session_Zone;
      begin
         --  A table's times are in the user's zone, the one a command
         --  with the Time.Zone_Service role is given (ADR 0079, section
         --  7; #2159). Petal's own local time follows it: the zone is
         --  opened afresh for each table, since the setting may have
         --  changed, and a new zone's cap can take an old one's place.

         if Zone_Cap /= Rose.Capabilities.Null_Capability then
            Rose.Local_Zone.Open (Zone_Cap);
         end if;

         --  A table's times are as short as the clock allows: without a
         --  clock, or with one that is a guess, each is shown with its
         --  date (#1403).

         if Clock_Cap /= Rose.Capabilities.Null_Capability then
            begin
               if not Rose.Clock.Is_Open then
                  Rose.Clock.Open (Clock_Cap);
               end if;
               if Rose.Clock.Realtime_Is_Trusted then
                  Now := Interfaces.Integer_64 (Rose.Clock.Realtime);
               end if;
            exception
               when Program_Error | Invocation_Error =>
                  null;
            end;
         end if;

         Render :=
           Petal.Adapters.Start
             (Canonical => False,
              Columns   =>
                (if Stage > 0 and then Is_Last and then Has_Chosen
                 then Chosen_Columns (1 .. Chosen_Length) else ""),
              Defaults  => Table_Columns,
              Now       => Now,
              Output    => Rose.Standard_Streams.Standard_Output,
              Release   => Rose.Capabilities.Null_Capability,
              Owns_Caps => False,
              Offset    =>
                (if Rose.Local_Zone.Is_Open
                 then Rose.Local_Zone.Offset'Access else null),
              Zone      =>
                (if Rose.Local_Zone.Is_Open
                 then Rose.Local_Zone.Name else ""));
         if Render = Petal.Adapters.No_Adapter then
            Fail ("writes records, and petal has too many text adapters"
                  & " running");
            return;
         end if;
         Output_Cap := Petal.Adapters.Write_Cap (Render);
      end Start_Render;

      -------------------
      -- Table_Columns --
      -------------------

      function Table_Columns return String is
         Found : Boolean := False;
         First : Positive := 1;
         Last  : Natural := 0;
      begin
         declare
            Table : constant String := Petal.Session.Views;
         begin
            if Console_Records.Kind = Record_Stream then
               Petal.Views.Find_Columns
                 (Table,
                  Console_Records.Name (1 .. Console_Records.Length),
                  Found, First, Last);
            elsif Console_Records.Kind = Any_Record
              and then Console_Records.Has_Id
            then
               Petal.Views.Find_Columns_Id
                 (Table, Console_Records.Id, Found, First, Last);
            end if;
            return (if Found then Table (First .. Last) else "");
         end;
      end Table_Columns;

      -------------------
      -- Warn_Unneeded --
      -------------------

      procedure Warn_Unneeded is
         Roles : Role_Cap_Array renames Item.Role_Caps;
      begin
         if not (for some Role of Roles (1 .. Item.Role_Cap_Count) =>
                   Is_Categorised (Role))
         then
            Warn (Command_Name & " needs no elevation");
            return;
         end if;

         for I in 1 .. Petal.Privileges.Count (Sudo) loop
            declare
               Name : constant String := Petal.Privileges.Item (Sudo, I);
            begin
               if not (for some Role of Roles (1 .. Item.Role_Cap_Count) =>
                         Is_Categorised (Role)
                         and then Petal.Privileges.Covers
                                    (Name, Value (Item, Role.Category)))
               then
                  Warn (Command_Name & " does not need " & Name);
               end if;
            end;
         end loop;
      end Warn_Unneeded;

   begin
      --  In a pipeline, the pipe from the stage before is already there,
      --  and this stage starts the one to the stage after.

      if From_Pipe then
         Input_Cap := Pipes (Stage - 1).Reader.Get_Read_Cap;
      end if;

      if To_Pipe then
         Open_Pipe;
      end if;

      --  Bind the words: options by name, then the positional arguments
      --  in declaration order, with a String_List taking the rest.

      while Next_Index <= Count and then not Failed loop
         declare
            Word : constant String := Word_Text (Next_Index);
         begin
            if not Options_Done and then Word = "--" then
               Options_Done := True;

            elsif not Options_Done
              and then Word'Length > 2
              and then Word (Word'First .. Word'First + 1) = "--"
            then
               declare
                  Option  : constant String :=
                    Word (Word'First + 2 .. Word'Last);
                  Equals  : Natural := 0;
                  Index   : Natural;
                  Negated : Boolean := False;
               begin
                  for I in Option'Range loop
                     if Option (I) = '=' then
                        Equals := I;
                        exit;
                     end if;
                  end loop;

                  declare
                     Name : constant String :=
                       (if Equals = 0 then Option
                        else Option (Option'First .. Equals - 1));
                  begin
                     Index := Find_Named (Name);
                     if Index = 0
                       and then Name'Length > 3
                       and then Name (Name'First .. Name'First + 2) = "no-"
                     then
                        Index := Find_Named
                          (Name (Name'First + 3 .. Name'Last));
                        Negated := Index > 0
                          and then Item.Arguments (Index).Of_Type
                                     = Boolean_Type;
                        if not Negated then
                           Index := 0;
                        end if;
                     end if;

                     if Index = 0 then
                        Fail ("unknown option --" & Name);
                     elsif Item.Arguments (Index).Of_Type = Boolean_Type
                       and then Equals = 0
                     then
                        Values (Index) :=
                          (Is_Set => True,
                           Word   => (if Negated then 0 else 1),
                           others => <>);
                     elsif Equals > 0 then
                        Set_Value
                          (Index, Option (Equals + 1 .. Option'Last),
                           (Equals + 1, Option'Last),
                           From_Line => True);
                     elsif Next_Index < Count then
                        Next_Index := Next_Index + 1;
                        Set_Value
                          (Index, Word_Text (Next_Index),
                           Words (Next_Index), From_Line => True);
                     else
                        Fail ("option --" & Name & " needs a value");
                     end if;
                  end;
               end;

            elsif not Options_Done
              and then Word'Length > 1
              and then Word (Word'First) = '-'
              and then Word (Word'First + 1) not in '0' .. '9'
            then
               for I in Word'First + 1 .. Word'Last loop
                  declare
                     Index : constant Natural := Find_Short (Word (I));
                  begin
                     if Index = 0 then
                        Fail ("invalid option -- '" & Word (I) & "'");
                        exit;
                     elsif Item.Arguments (Index).Of_Type = Boolean_Type
                     then
                        Values (Index) :=
                          (Is_Set => True,
                           Word   =>
                             (if not Item.Arguments (Index).Has_Short_Value
                              or else Item.Arguments (Index).Short_Value
                              then 1 else 0),
                           others => <>);
                     else
                        if I < Word'Last then
                           Set_Value
                             (Index, Word (I + 1 .. Word'Last),
                              (I + 1, Word'Last),
                              From_Line => True);
                        elsif Next_Index < Count then
                           Next_Index := Next_Index + 1;
                           Set_Value
                             (Index, Word_Text (Next_Index),
                              Words (Next_Index), From_Line => True);
                        else
                           Fail ("option -" & Word (I) & " needs a value");
                        end if;
                        exit;
                     end if;
                  end;
               end loop;

            else
               declare
                  Index : constant Natural := Next_Positional;
               begin
                  if Index = 0 then
                     Fail ("extra operand '" & Word & "'");
                  else
                     Set_Value
                       (Index, Word, Words (Next_Index), From_Line => True);
                  end if;
               end;
            end if;
         end;
         Next_Index := Next_Index + 1;
      end loop;

      --  Defaults. The shell supplies them, so the command receives every
      --  argument.

      for Index in 1 .. Item.Argument_Count loop
         exit when Failed;
         declare
            Argument : Argument_Record renames Item.Arguments (Index);
         begin
            if Values (Index).Is_Set
              or else Argument.Of_Type = String_List_Type
            then
               null;
            elsif Is_Output_Stream (Item, Argument) then

               --  The job's standard output, whose cap is known once the
               --  redirection is made.

               Values (Index) := (Is_Set => True, others => <>);
            elsif Argument.Is_View then

               --  The bound's view, in View_Text, which is found below,
               --  once the stage before is known.

               Values (Index) :=
                 (Is_Set => True, From_Line => False, others => <>);
            elsif Defaults_To_Standard_Input (Item, Argument) then

               --  The command's standard input: petal's own, or a pipe.

               Values (Index) :=
                 (Is_Set => True,
                  Cap    => Input_Cap,
                  others => <>);
            elsif Defaults_To_Null (Item, Argument) then

               --  An optional interface that isn't given: the command
               --  gets the null cap for it (#2301).

               Values (Index) :=
                 (Is_Set => True, From_Line => False, others => <>);
            elsif Argument.Has_Default then
               Set_Value (Index, Value (Item, Argument.Default),
                          Argument.Default, From_Line => False);
            elsif Argument.Accept_Count > 0
              and then Is_In_Directory (Item, Argument)
            then
               Values (Index).Is_Set := True;
               Bind_List (Index, "", From_Current => True);
            elsif Is_In_Directory (Item, Argument) then
               declare
                  Found : Boolean;
               begin
                  Petal.Session.Current_Grant
                    (View_Of (Item, Argument), Values (Index).Cap, Found);
                  if Found then
                     Values (Index).Is_Set := True;
                  elsif Petal.Session.Current_Directory_Name = "" then
                     Fail ("missing argument " & Argument_Name (Index));
                  else
                     Fail (Petal.Session.Path_Error);
                  end if;
               end;
            else
               Fail ("missing argument " & Argument_Name (Index));
            end if;
         end;
      end loop;

      --  A version argument given a directory (#1384): the file in it is
      --  named after the last segment of the word of the one file that
      --  the command reads, a Reader or a File named in the command line.
      --  With none, or more than one, there is no name to give it.

      for Index in 1 .. Item.Argument_Count loop
         exit when Failed;
         if Values (Index).Into_Directory then
            declare
               use all type Petal.Session.Version_Lookup;
               Directory : constant String :=
                 Line (Values (Index).Path.First .. Values (Index).Path.Last);
               Base      : constant String :=
                 (if Directory (Directory'Last) = '/'
                  then Directory (Directory'First .. Directory'Last - 1)
                  else Directory);
               Source    : Natural := 0;
               Sources   : Natural := 0;
               Result    : Petal.Session.Version_Lookup;
            begin
               for Other in 1 .. Item.Argument_Count loop
                  if Other /= Index
                    and then (Is_Input_Stream (Item, Item.Arguments (Other))
                              or else Is_In_File
                                        (Item, Item.Arguments (Other)))
                    and then Values (Other).Path.Last
                               >= Values (Other).Path.First
                  then
                     Sources := Sources + 1;
                     Source := Other;
                  end if;
               end loop;

               if Sources /= 1 then
                  Fail ("'" & Directory & "' is a directory");
               else
                  declare
                     Word : constant String :=
                       Line (Values (Source).Path.First
                             .. Values (Source).Path.Last);
                     Name : constant String :=
                       Petal.Command_Lines.Last_Segment (Word);
                     Path : constant String := Base & "/" & Name;
                  begin
                     if Name = "" then
                        Fail ("'" & Word & "' has no name for a file in '"
                              & Directory & "': name the file");
                     elsif Petal.Session.Has_Scheme (Path) then
                        if not Is_URL_Target (Item, Item.Arguments (Index))
                        then
                           Fail ("'" & Directory & "': names something to"
                                 & " read, not a file");
                        else
                           Petal.Session.Open_Target
                             (Path, Values (Index).Cap, Result);
                           if Result /= Version_Made then
                              Fail (Petal.Session.Path_Error);
                           end if;
                        end if;
                     else
                        Petal.Session.New_Version
                          (Path, Values (Index).Cap, Result);
                        case Result is
                           when Version_Made =>
                              null;
                           when Not_A_Version_File =>
                              Fail ("'" & Path & "' is not a file");
                           when No_Version | Record_File
                              | Appending_Records
                           =>
                              Fail ("cannot write '" & Path & "'");
                           when Bad_Path =>
                              Fail (Petal.Session.Path_Error);
                        end case;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      --  A background job can't read the console, which would take the
      --  user's keys, and the readers and versions that petal opens for
      --  it are released when Launch returns (#142).

      if not Failed and then Job /= null
        and then ((not From_Pipe
                   and then (for some Stream of
                               Item.Streams (1 .. Item.Stream_Count)
                             => Stream.Kind = Input_Stream))
                  or else (for some Index in 1 .. Item.Argument_Count =>
                             Is_Input_Stream (Item, Item.Arguments (Index))
                             and then Values (Index).Cap
                               = Rose.Standard_Streams.Standard_Input))
      then
         Fail ("reads standard input, which a background job can't have");
      end if;

      if not Failed and then Job /= null
        and then (Petal.Session.Holds_Files or else Petal.Removals.Held)
      then
         Fail ("reads or writes a file through petal, which a background"
               & " job can't do yet");
      end if;

      --  The redirection is petal's: the command sees only a writer, and
      --  petal commits the file's version when the command completes
      --  (ADR 0026; #338). It comes after the arguments, so that a file
      --  that an argument has a version of is reported.

      --  An argument that defaults to Standard_Output, given a file, is
      --  that redirection (#1226).

      for Index in 1 .. Item.Argument_Count loop
         exit when Failed;
         if Is_Output_Stream (Item, Item.Arguments (Index))
           and then Values (Index).From_Line
           and then Values (Index).Text.Last >= Values (Index).Text.First
         then
            if Output.Kind /= Console_Output then
               Fail ("standard output is redirected more than once");
            else
               Target :=
                 (Kind   => Replace_Output,
                  Target => Values (Index).Text);
            end if;
         end if;
      end loop;

      --  A background job's output can't go to a file yet: the version
      --  is committed when the command completes (#142).

      if not Failed and then Job /= null and then Target.Kind /= Console_Output
      then
         Fail ("writes to a file, which a background job can't do yet");
      end if;

      --  A stage's output goes to the next stage, and only the last
      --  stage's can go to a file.

      if not Failed and then To_Pipe and then Target.Kind /= Console_Output
      then
         Fail ("writes to a file, and so can't come before |");
      end if;

      if not Failed and then Target.Kind /= Console_Output then
         if not (for some Stream of Item.Streams (1 .. Item.Stream_Count)
                   => Stream.Kind = Output_Stream)
           and then not (for some Argument of
                           Item.Arguments (1 .. Item.Argument_Count)
                         => Is_Output_Stream (Item, Argument))
         then
            Fail ("has no standard output to redirect");
         else
            declare
               use all type Petal.Session.Version_Lookup;
               Name   : constant String :=
                 Line (Target.Target.First .. Target.Target.Last);
               Result : Petal.Session.Version_Lookup;
            begin
               Petal.Session.Redirect_Output
                 (Path    => Name,
                  Append  => Target.Kind = Append_Output,
                  Records => Petal.Stream_Types.Writes_Records (Item),
                  Output  => Output_Cap,
                  Result  => Result);
               case Result is
                  when Version_Made =>
                     null;
                  when Not_A_Version_File =>
                     Fail ("'" & Name & "' is not a file");
                  when No_Version =>
                     Fail ("cannot write '" & Name & "'");
                  when Bad_Path =>
                     Fail (Petal.Session.Path_Error);
                  when Record_File =>
                     Fail ("writes text, and '" & Name
                           & "' is a record file");
                  when Appending_Records =>
                     Fail ("can't add records to '" & Name
                           & "', an ordinary file that isn't empty");
               end case;
            end;
         end if;
      end if;

      --  A stream that carries records (#1216) goes to the console, which
      --  shows text, unless standard output is redirected, when the file
      --  holds the list. Records to text go through a text adapter of
      --  petal's own (#1217), and text to records is refused (ADR 0013,
      --  section 5), as an error here, before the command starts. In a
      --  pipeline, a stream to or from another stage is noted, and Join
      --  checks it.

      if not Failed then
         for Stream of Item.Streams (1 .. Item.Stream_Count) loop
            if Stream.Kind = Input_Stream and then From_Pipe then
               if Is_Typed (Stream) then
                  Note (Pipe_Input, Record_Stream,
                        Value (Item, Stream.Record_Name));
               else
                  Note (Pipe_Input, Text_Stream);
               end if;
            elsif Stream.Kind = Output_Stream and then To_Pipe then
               if Is_Typed (Stream) then
                  Note (Pipe_Output, Record_Stream,
                        Value (Item, Stream.Record_Name));
               else
                  Note (Pipe_Output, Text_Stream);
               end if;
            elsif Is_Typed (Stream)
              and then not (Stream.Kind = Output_Stream
                            and then Target.Kind /= Console_Output)
            then
               declare
                  use all type Petal.Stream_Types.Connection;
                  Name  : constant String := Value (Item, Stream.Record_Name);
                  Input : constant Boolean := Stream.Kind = Input_Stream;
               begin
                  case Petal.Stream_Types.Connect
                    (Producer => (if Input then "" else Name),
                     Consumer => (if Input then Name else ""))
                  is
                     when Text_Adapter =>
                        Wants_Render := True;
                        Note (Console_Records, Record_Stream, Name);
                     when Refused =>
                        Fail ("reads " & Name & " records, and the console"
                              & " gives text");
                     when Direct | View_Mapping =>
                        null;
                  end case;
               end;
               exit when Failed;
            end if;
         end loop;
      end if;

      --  The same for stream arguments that carry records (idle#142): an
      --  input that isn't given is the console, and so is an output if
      --  standard output isn't redirected. In a pipeline, they are the
      --  pipes, and are noted as the streams above are.

      for Index in 1 .. Item.Argument_Count loop
         exit when Failed;
         declare
            Argument : Argument_Record renames Item.Arguments (Index);
            Of_T     : constant Boolean :=
              Carries_Records (Argument)
              and then Is_Generic (Item)
              and then Carried (Item, Argument)
                         = Value (Item, Item.Type_Parameter);
            What     : constant String :=
              (if not Carries_Records (Argument) or else Of_T then ""
               else " " & Carried (Item, Argument));

            procedure Note_Pipe (Stream : in out Stage_Stream);
            --  Note what the argument carries through its pipe.

            ---------------
            -- Note_Pipe --
            ---------------

            procedure Note_Pipe (Stream : in out Stage_Stream) is
            begin
               if not Carries_Records (Argument) then
                  Note (Stream, Text_Stream);
               elsif Of_T then
                  Note (Stream, Any_Record);
               else
                  Note (Stream, Record_Stream, Carried (Item, Argument));
               end if;
            end Note_Pipe;

         begin
            if From_Pipe
              and then Is_Input_Stream (Item, Argument)
              and then Values (Index).Cap = Input_Cap
            then
               Note_Pipe (Pipe_Input);
            elsif To_Pipe and then Is_Output_Stream (Item, Argument) then
               Note_Pipe (Pipe_Output);
            elsif not Carries_Records (Argument) then
               null;
            elsif Is_Input_Stream (Item, Argument)
              and then Values (Index).Cap
                         = Rose.Standard_Streams.Standard_Input
            then
               Fail ("reads" & What & " records, and the console gives"
                     & " text");
            elsif Is_Output_Stream (Item, Argument)
              and then Target.Kind = Console_Output
            then
               Wants_Render := True;
               if Of_T then
                  Note (Console_Records, Any_Record);
               else
                  Note (Console_Records, Record_Stream,
                        Carried (Item, Argument));
               end if;
            end if;
         end;
      end loop;

      --  A generic command that reads a list file (#1743): the file's
      --  header names its records by type id, which petal finds the view
      --  of for a command with a bound, below, and notes as what the
      --  command writes to the stage after it. Petal reads the header
      --  through a reader of its own, so the command's starts with it.

      if not Failed and then Is_Generic (Item) then
         for Index in 1 .. Item.Argument_Count loop
            declare
               Argument : Argument_Record renames Item.Arguments (Index);
               Path     : constant Slice := Values (Index).Path;
            begin
               if Is_Input_Stream (Item, Argument)
                 and then Carries_Records (Argument)
                 and then Carried (Item, Argument)
                            = Value (Item, Item.Type_Parameter)
                 and then Path.Last >= Path.First
               then
                  File_Input := Index;
                  Petal.Session.Read_List_Type
                    (Line (Path.First .. Path.Last), File_Id, File_Result);
               end if;
            end;
         end loop;
      end if;

      --  The join with the stage before, and what goes to the stage
      --  after.

      if not Failed and then From_Pipe then
         Join;
      end if;

      if not Failed and then To_Pipe then
         if File_Input > 0
           and then Pipe_Output.Kind = Any_Record
           and then Petal.Session."=" (File_Result, Petal.Session.List_Found)
         then
            Pipe_Output.Has_Id := True;
            Pipe_Output.Id := File_Id;
         end if;
         Stage_Outputs (Stage) := Pipe_Output;
      end if;

      --  The records of a generic command that reach the console are
      --  those it reads, as for a pipe: the table's default columns are
      --  theirs (#1403).

      if not Failed and then Console_Records.Kind = Any_Record then
         if From_Pipe and then Pipe_Input.Kind = Any_Record then
            Console_Records := Stage_Outputs (Stage - 1);
         elsif File_Input > 0
           and then Petal.Session."=" (File_Result, Petal.Session.List_Found)
         then
            Console_Records.Has_Id := True;
            Console_Records.Id := File_Id;
         end if;
      end if;

      --  A command with a bound reads its records through a view (ADR
      --  0048, section 5; #1343): the default view, as its bound, of the
      --  records that the stage before it writes, by their name, or of
      --  those of the list file it reads, by the type id in the file's
      --  header (#1743). Petal finds it in //system/views and passes it
      --  as the view argument. A missing view, or two, is an error here,
      --  before anything starts (ADR 0013, section 5). Join has noted
      --  that the command writes the records it reads.

      if not Failed and then Is_Bounded (Item) then
         declare
            use all type Petal.Views.Lookup_Result;
            use all type Petal.Session.List_Lookup;
            Bound   : constant String := Value (Item, Item.Bound);
            Lead    : constant String :=
              "reads its records through a view of " & Bound;
            Table   : constant String := Petal.Session.Views;
            Result  : Petal.Views.Lookup_Result;
            First   : Positive;
            Last    : Natural;
            S_First : Positive;
            S_Last  : Natural;

            procedure Report (Source : String);
            --  Keep the view that was looked up, of Source's records, or
            --  fail with why there is none.

            ------------
            -- Report --
            ------------

            procedure Report (Source : String) is
            begin
               case Result is
                  when Found =>
                     if Last - First + 1 > View_Text'Length then
                        Fail (Lead & ", and the view of " & Source
                              & " is too long");
                     else
                        View_Length := Last - First + 1;
                        View_Text (1 .. View_Length) :=
                          Table (First .. Last);
                     end if;
                  when No_View =>
                     Fail (Lead & ", and there is no view of " & Source
                           & " as " & Bound);
                  when Ambiguous =>
                     Fail (Lead & ", and there are two default views of "
                           & Source & " as " & Bound);
               end case;
            end Report;

         begin
            if File_Input > 0 then
               declare
                  Path : constant Slice := Values (File_Input).Path;
                  Name : constant String := Line (Path.First .. Path.Last);
               begin
                  case File_Result is
                     when Not_A_List =>
                        Fail (Lead & ", and '" & Name
                              & "' is not a list of records");
                     when Not_Readable =>
                        Fail (Lead & ", and petal can't read the header of '"
                              & Name & "'");
                     when List_Found =>
                        Petal.Views.Find_Id
                          (Table, File_Id, Bound, Result, First, Last,
                           S_First, S_Last);
                        Report
                          (if S_Last >= S_First
                           then Table (S_First .. S_Last)
                           else "the records of '" & Name & "'");
                  end case;
               end;
            elsif not From_Pipe or else Pipe_Input.Kind /= Any_Record then
               Fail (Lead & ", which petal gives only to the records of a"
                     & " file or of the command before it");
            elsif Stage_Outputs (Stage - 1).Kind = Record_Stream then
               declare
                  Before : Stage_Stream renames Stage_Outputs (Stage - 1);
                  Source : constant String :=
                    Before.Name (1 .. Before.Length);
               begin
                  Petal.Views.Find (Table, Source, Bound, Result, First, Last);
                  Report (Source);
               end;
            elsif Stage_Outputs (Stage - 1).Kind = Any_Record
              and then Stage_Outputs (Stage - 1).Has_Id
            then
               Petal.Views.Find_Id
                 (Table, Stage_Outputs (Stage - 1).Id, Bound, Result,
                  First, Last, S_First, S_Last);
               Report
                 (if S_Last >= S_First
                  then Table (S_First .. S_Last)
                  else "the records of the command before it");
            else
               Fail (Lead & ", and the command before it doesn't say"
                     & " which records it writes");
            end if;
         end;
      end if;

      --  Records that ">>" adds to a record file go after its own only if
      --  they are of its record (#1755). Petal says so here if it knows
      --  the type id of what the command writes: from its metadata, or
      --  for a generic command, from the list file it reads or the stage
      --  before it. The records command refuses the rest as they come,
      --  and the command's write fails.

      if not Failed and then Target.Kind = Append_Output
        and then Petal.Stream_Types.Writes_Records (Item)
      then
         declare
            use type Interfaces.Unsigned_64;
            use all type Petal.Session.List_Lookup;
            Name    : constant String :=
              Line (Target.Target.First .. Target.Target.Last);
            Of_T    : Boolean;
            Known   : Boolean;
            Id      : Interfaces.Unsigned_64;
            Held_Id : Interfaces.Unsigned_64;
            Held    : Petal.Session.List_Lookup;
         begin
            Petal.Stream_Types.Output_Type (Item, Of_T, Known, Id);
            if Of_T then
               if File_Input > 0 and then File_Result = List_Found then
                  Known := True;
                  Id := File_Id;
               elsif From_Pipe
                 and then Stage_Outputs (Stage - 1).Kind = Any_Record
                 and then Stage_Outputs (Stage - 1).Has_Id
               then
                  Known := True;
                  Id := Stage_Outputs (Stage - 1).Id;
               end if;
            end if;

            if Known then
               Petal.Session.Read_List_Type (Name, Held_Id, Held);
               if Held = List_Found and then Held_Id /= Id then
                  Fail ("writes records of another type than '" & Name
                        & "' holds");
               end if;
            end if;
         end;
      end if;

      if not Failed and then Wants_Render and then Job /= null then
         Fail ("writes records to the console, which a background job"
               & " can't do yet");
      end if;

      --  columns at the end of a pipeline chooses the columns of the
      --  table that its last command shows at the console (#1403), so
      --  the command has to write records there.

      if not Failed and then Stage > 0 and then Is_Last and then Has_Chosen
        and then not Wants_Render
      then
         Fail ("doesn't write a table to the console, so columns has no"
               & " columns to choose");
      end if;

      if not Failed and then Wants_Render then
         Start_Render;
      end if;

      --  A command that serves an interpreter runs at the prompt, which
      --  petal then runs with it (#1632). It can end a pipeline, which
      --  waits for it, as long as it completes with no interpreter, but
      --  it can't write to a pipe or run as a background job.

      if not Failed and then Serving > 0
        and then (To_Pipe or else Job /= null)
      then
         Fail ("serves an interpreter, which can't write to a pipe or be a"
               & " background job");
      end if;

      --  An output that the command passes on to another process is the
      --  Writer of where it goes: the console's, or the file's. A pipe's
      --  can't be passed on yet (#1632).

      if not Failed
        and then (for some Argument of
                    Item.Arguments (1 .. Item.Argument_Count)
                  => Is_Output_Stream (Item, Argument)
                     and then Argument.As_Interface)
      then
         if To_Pipe or else Wants_Render then
            Fail ("passes its output on, which can't go to a pipe yet");
         elsif Target.Kind /= Console_Output then
            Output_Writer := Petal.Session.Redirection_Writer;
         elsif Terminal_Cap /= Rose.Capabilities.Null_Capability then
            begin
               Output_Writer := Console.Writer_Cap;
            exception
               when Invocation_Error =>
                  Output_Writer := Rose.Capabilities.Null_Capability;
            end;
         end if;

         if not Failed
           and then Output_Writer = Rose.Capabilities.Null_Capability
         then
            Fail ("passes its output on, and petal has no writer for it");
         end if;
      end if;

      --  The roles that "with" gives (#2228). Each names one of the
      --  command's roles that petal could give, with no category, which
      --  only the rights broker gives (ADR 0021). Its command completes
      --  with a cap of the role's interface, and runs in a bank that
      --  petal destroys when the command ends, as an interpreter's
      --  command does.

      if Bound.Count > 0 and then not Failed
        and then (Stage > 0 or else Job /= null)
      then
         Fail ("is given roles with ""with"", which a pipeline or a"
               & " background job can't have yet");
      end if;

      for Index in 1 .. Bound.Count loop
         exit when Failed;
         declare
            Typed   : constant String :=
              Line (Bound.Items (Index).Role.First
                    .. Bound.Items (Index).Role.Last);
            Name    : constant String :=
              Line (Bound.Items (Index).Server.First
                    .. Bound.Items (Index).Server.Last);
            Role_At : Natural := 0;
         begin
            for R in 1 .. Item.Role_Cap_Count loop
               if Petal.Command_Lines.Names_Role
                 (Typed, Value (Item, Item.Role_Caps (R).Name))
               then
                  Role_At := R;
               end if;
            end loop;

            --  The streams aren't among the role caps: they are bound as
            --  streams, and a redirection gives one.

            if Role_At = 0
              and then (Petal.Command_Lines.Names_Role
                          (Typed, "Standard_Input")
                        or else Petal.Command_Lines.Names_Role
                                  (Typed, "Standard_Output")
                        or else Petal.Command_Lines.Names_Role
                                  (Typed, "Standard_Error"))
            then
               Fail ("petal can't give the stream " & Typed
                     & " from a command");
            elsif Role_At = 0 then
               Fail ("has no role " & Typed);
            else
               declare
                  Role      : Role_Cap_Record renames
                    Item.Role_Caps (Role_At);
                  Wanted    : constant String :=
                    Value (Item, Role.Interface_Name);
                  Interrupt : Rose.Capabilities.Capability;
                  Result    : Server_Start;
               begin
                  if Is_Categorised (Role) then
                     Fail ("the role " & Typed & " is privileged ("
                           & Value (Item, Role.Category)
                           & "), and only rights gives it");
                  elsif not Petal.Command_Lines.Is_Bindable (Role.Kind)
                    or else Wanted = ""
                  then
                     Fail ("petal can't give the role " & Typed
                           & " from a command");
                  else
                     Start_Server
                       (Name, Wanted, H, Bound_Caps (Index), Interrupt,
                        Result);
                     case Result is
                        when Started =>
                           null;
                        when Not_Found =>
                           Fail (Name & ": command not found");
                        when Not_A_Command =>
                           Fail (Name & ": not a command");
                        when Wrong_Result =>
                           Fail (Name & " doesn't complete with "
                                 & Wanted);
                        when Needs_Argument =>
                           Fail (Name & " has an argument with no"
                                 & " default, which with doesn't give");
                        when Needs_Console =>
                           Fail (Name & " needs the console, which a"
                                 & " command that with starts can't"
                                 & " have");
                        when Unsupported_Role =>
                           Fail (Name & " has a role that petal can't"
                                 & " give a command that with starts");
                        when Missing_Role =>
                           Fail ("petal has no role to give " & Name);
                        when No_Bank =>
                           Fail ("petal has no bank for " & Name);
                        when Not_Started =>
                           Fail (Name & " did not start");
                        when No_Result =>
                           Fail (Name & " gave no " & Wanted);
                     end case;
                  end if;
               end;
            end if;
         end;
      end loop;

      --  The commands that serve the command's interpreters, each in a
      --  bank that petal destroys when the command ends (#1632).

      for Index in 1 .. Item.Argument_Count loop
         exit when Failed;
         if Values (Index).Interpreter then
            if Stage > 0 or else Job /= null then
               Fail ("is given an interpreter, which a pipeline or a"
                     & " background job can't have yet");
            else
               declare
                  Name   : constant String :=
                    Line (Values (Index).Text.First
                          .. Values (Index).Text.Last);
                  Result : Server_Start;
               begin
                  Start_Server
                    (Name, "Commands.Interpreter", H, Values (Index).Cap,
                     Values (Index).Interrupt, Result);
                  case Result is
                     when Started =>
                        null;
                     when Not_Found =>
                        Fail (Name & ": command not found");
                     when Not_A_Command =>
                        Fail (Name & ": not a command");
                     when Wrong_Result =>
                        Fail (Name & " doesn't serve an interpreter");
                     when Needs_Argument =>
                        Fail (Name & " has an argument with no default,"
                              & " which an interpreter isn't given");
                     when Needs_Console =>
                        Fail (Name & " needs the console, which an"
                              & " interpreter can't have");
                     when Unsupported_Role =>
                        Fail (Name & " has a role that petal can't give"
                              & " an interpreter");
                     when Missing_Role =>
                        Fail ("petal has no role to give " & Name);
                     when No_Bank =>
                        Fail ("petal has no bank for " & Name);
                     when Not_Started =>
                        Fail (Name & " did not start");
                     when No_Result =>
                        Fail (Name & " gave no interpreter");
                  end case;
               end;
            end if;
         end if;
      end loop;

      if Failed then
         End_Render;
         Release_Network;
         Release_Command_Surface;
         Release_Command_Observer;
         Release_Servers_Of (H);
         return;
      end if;

      --  The launch invocation (see Rose.Command_Line.Launch).

      declare
         Params      : aliased Rose.Invocation.Invocation_Record;
         Data        : array
           (0 .. Rose.Invocation.Max_Parameter_Words - 1) of Rose.Words.Word :=
             (others => 0);
         Word_Count  : Natural := 0;
         Caps        : Rose.Capabilities.Capability_Array
           (1 .. Rose.Launch_Manifests.Max_Caps) :=
           (others => Rose.Capabilities.Null_Capability);
         Cap_Count   : Natural := 0;
         Buffer_Last : Storage_Count := 0;
         Endpoint    : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Interrupt   : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         --  The signal cap for the command's Interrupt, which the console
         --  invokes on Ctrl-C while it runs in the foreground (#1076).

         Runner      : Petal.Runners.Runner_Id := Petal.Runners.No_Runner;
         Started     : Boolean := False;
         --  A stage before the last is called through Runner, which
         --  Start starts (ADR 0055, section 2).

         procedure Add_Item (Text : String);
         --  Add Text to the buffer, as the next item.

         procedure Send_Call
           (Call : aliased in out Rose.Invocation.Invocation_Record;
            To   : Rose.Capabilities.Capability);
         --  Make the launch call to To: the command's endpoint, or its
         --  runner.

         procedure Finish
           (Reply         : Rose.Invocation.Invocation_Record;
            Output_Closed : Boolean := False);
         --  The command has ended with Reply: report it. Output_Closed is
         --  True if the stage after it ended first, and closed the pipe
         --  while the command was still writing to it: a failure is then
         --  only that the rest of its output wasn't wanted, and isn't
         --  reported (ADR 0055, section 4).

         procedure Start (Ok : out Boolean);
         --  Start the stages before this one, and then this one, through
         --  its runner. Ok is False if one of them couldn't be started.

         procedure Start_Adapter (Ok : out Boolean);
         --  Start a text adapter that writes to this stage's pipe, and
         --  give the command the adapter's Write cap in place of the
         --  pipe's.

         procedure Keep_Stage;
         --  This stage of the background pipeline Job has started: give
         --  the job its runner, and the Hosts and Services for its words,
         --  which petal keeps until the job ends (#1723).

         procedure Start_Job;
         --  Start the command as job Job: launch it and its stage in a
         --  bank of the job's own, give the stage a cap for
         --  Job_End_Endpoint, make the launch call to the stage, and keep
         --  what petal got for the command with the job (#142).

         --------------
         -- Add_Item --
         --------------

         procedure Add_Item (Text : String) is
            Length : constant Storage_Count := Text'Length;
            Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
            Rest   : Storage_Count := Length;
         begin
            if Buffer_Last + Size > Argument_Buffer'Last then
               Fail ("the arguments are too long");
               return;
            end if;

            --  The length, little-endian.

            for I in Storage_Offset range 1 .. 4 loop
               Argument_Buffer (Buffer_Last + I) :=
                 Storage_Element (Rest mod 256);
               Rest := Rest / 256;
            end loop;
            for I in Text'Range loop
               Argument_Buffer
                 (Buffer_Last + 5 + Storage_Offset (I - Text'First)) :=
                 Character'Pos (Text (I));
            end loop;
            Argument_Buffer (Buffer_Last + 5 + Length .. Buffer_Last + Size)
              := (others => 0);
            Buffer_Last := Buffer_Last + Size;
         end Add_Item;

         ------------
         -- Finish --
         ------------

         procedure Finish
           (Reply         : Rose.Invocation.Invocation_Record;
            Output_Closed : Boolean := False)
         is
            Completed : constant Boolean :=
              not Reply.Control.Flags (Rose.Invocation.Error)
              and then not (Reply.Control.Flags (Rose.Invocation.Send_Words)
                            and then Reply.Data (0) /= 0);
         begin
            if Gave_Console then
               Reset_Console;
            end if;

            if Output_Closed and then not Completed then
               return;
            end if;

            --  A pipeline's redirection ends when every stage has (ADR
            --  0055, section 4).

            if Stage = 0 then
               Petal.Session.End_Redirection (Completed => Completed);
            elsif not Completed then
               Pipeline_Completed := False;
            end if;

            if Reply.Control.Flags (Rose.Invocation.Error)
              and then Rose.Invocation."="
                         (Reply.Control.Error, Rose.Invocation.Interrupted)
            then

               --  Interrupt ended the command (#1076).

               Line_Interrupted := True;
               Fail ("interrupted");
            elsif Reply.Control.Flags (Rose.Invocation.Error) then
               Fail ("the launch call failed");
            elsif Reply.Control.Flags (Rose.Invocation.Send_Words)
              and then Reply.Data (0) /= 0
            then
               if Natural (Reply.Control.Last_Sent_Word) >= 1
                 and then Reply.Data (1) /= 0
               then
                  declare
                     Length  : constant Natural :=
                       Natural'Min
                         (Natural (Reply.Data (1)), Argument_Buffer'Length);
                     Message : String (1 .. Length)
                       with Import, Address => Argument_Buffer'Address;
                  begin

                     --  A command that handles Interrupt fails with
                     --  "interrupted" when its main catches
                     --  Rose.Interfaces.Objects.Interrupted (#1076).

                     if Message = "interrupted" then
                        Line_Interrupted := True;
                     end if;
                     Fail (Message);
                  end;
               else
                  Fail ("failed");
               end if;
            end if;
         end Finish;

         ----------------
         -- Keep_Stage --
         ----------------

         procedure Keep_Stage is
         begin
            for Value of Values loop
               if Value.Network
                 and then Job.Network_Count < Job.Network'Last
               then
                  Job.Network_Count := Job.Network_Count + 1;
                  Job.Network (Job.Network_Count) := Value.Cap;
                  Value.Network := False;
               end if;
            end loop;
         end Keep_Stage;

         ---------------
         -- Send_Call --
         ---------------

         procedure Send_Call
           (Call : aliased in out Rose.Invocation.Invocation_Record;
            To   : Rose.Capabilities.Capability)
         is
         begin
            Rose.System_Calls.Initialize_Send (Call, To);
            for I in 0 .. Word_Count - 1 loop
               Rose.System_Calls.Send_Word (Call, Data (I));
            end loop;
            Rose.System_Calls.Send_Caps (Call, Caps (1 .. Cap_Count));

            --  The whole buffer is lent writable, so that the command can
            --  write its failure message into it (#431).

            Rose.System_Calls.Send_Buffer
              (Call, Argument_Buffer'Length, Argument_Buffer'Address, True);
            Rose.System_Calls.Receive_Words (Call, 2);
            if Result_Caps > 0 then
               Rose.System_Calls.Receive_Caps (Call, Result_Caps);
            end if;
            Rose.System_Calls.Invoke_Capability (Call);
         end Send_Call;

         -----------
         -- Start --
         -----------

         procedure Start (Ok : out Boolean) is
            No_Cap     : constant Rose.Capabilities.Capability :=
              Rose.Capabilities.Null_Capability;
            Releases   : Petal.Runners.Release_Array (1 .. 2);
            Last       : Natural := 0;
            Identifier : Rose.Objects.Capability_Identifier := 0;
            --  For a stage of a background pipeline, the identifier that
            --  its runner reports the end with (#1723).
         begin
            Ok := False;
            if Start_Before /= null then
               Start_Before (Ok);
               if not Ok then
                  return;
               end if;
               Ok := False;
            end if;

            if To_Pipe and then Pipes (Stage).Adapted then
               Start_Adapter (Ok);
               if not Ok then
                  return;
               end if;
               Ok := False;
            end if;

            if not Petal.Runners.Available then
               Fail ("too many stages and jobs running");
               return;
            end if;

            --  The command is in the pipeline's bank. Under time, the
            --  stage's processes are charged to its own account (#1837).

            Petal.Timing.Charge (Stage, Command_Name);
            begin
               Endpoint := Client.Launch_Command (Pipeline_Bank.Bank_Cap);
            exception
               when Invocation_Error =>
                  null;
            end;
            Petal.Timing.Stop_Charging;

            if Endpoint = No_Cap then
               Fail ("cannot launch");
               return;
            end if;

            if Job /= null then
               Job.Stage_Ids (Stage) := Next_Identifier;
               Stage_Jobs.Insert (Job.Stage_Ids (Stage), Job);
               Identifier := Job.Stage_Ids (Stage);
            end if;

            --  The writer that the runner releases when the command
            --  ends, so that the next stage reads the end of the stream,
            --  and whose caps it then deletes: the pipe's, or the text
            --  adapter's, which writes the rest of its text into the pipe
            --  and then releases the pipe's writer itself. If the pipe's
            --  writer is already gone when the command ends, the runner
            --  says the output was closed.

            if To_Pipe and then Pipes (Stage).Adapter_Open then
               Last := Last + 1;
               Releases (Last) := (Adapter => Pipes (Stage).Adapter,
                                   others  => <>);
               Pipes (Stage).Adapter_Open := False;
            elsif To_Pipe then
               Last := Last + 1;
               Releases (Last) :=
                 (Write   => Pipes (Stage).Writer.Get_Write_Cap,
                  Release => Pipes (Stage).Writer.Get_Release_Cap,
                  Pipe    => Pipes (Stage).Id,
                  others  => <>);
               if Pipes (Stage).Writer.Get_Interface_Cap /= No_Cap then
                  Rose.System_Calls.Delete_Cap
                    (Pipes (Stage).Writer.Get_Interface_Cap);
               end if;
               Pipes (Stage).Writer_Moved := True;
            end if;

            --  The runner has the command's endpoint, and makes the
            --  launch call in petal's place.

            Runner :=
              Petal.Runners.Start
                (Endpoint   => Endpoint,
                 Words      =>
                   Petal.Runners.Word_Array (Data (0 .. Word_Count - 1)),
                 Caps       => Caps (1 .. Cap_Count),
                 Buffer     => Argument_Buffer,
                 Releases   => Releases (1 .. Last),
                 Identifier => Identifier);
            Endpoint := No_Cap;

            Started := True;
            Ok := True;
         end Start;

         -------------------
         -- Start_Adapter --
         -------------------

         procedure Start_Adapter (Ok : out Boolean) is
            Write : Rose.Capabilities.Capability;
         begin
            Ok := False;

            --  The adapter writes canonical lines into the pipe, and has
            --  the pipe's writer, which it releases when it ends.

            Pipes (Stage).Adapter :=
              Petal.Adapters.Start
                (Canonical => True,
                 Columns   => "",
                 Defaults  => "",
                 Now       => Petal.Adapters.No_Now,
                 Output    => Pipes (Stage).Writer.Get_Write_Cap,
                 Release   => Pipes (Stage).Writer.Get_Release_Cap,
                 Owns_Caps => True,
                 Pipe      => Pipes (Stage).Id);
            if Pipes (Stage).Adapter = Petal.Adapters.No_Adapter then
               Fail ("cannot start its text adapter: petal has too many"
                     & " running");
               return;
            end if;
            if Pipes (Stage).Writer.Get_Interface_Cap
              /= Rose.Capabilities.Null_Capability
            then
               Rose.System_Calls.Delete_Cap
                 (Pipes (Stage).Writer.Get_Interface_Cap);
            end if;
            Pipes (Stage).Writer_Moved := True;
            Pipes (Stage).Adapter_Open := True;
            Write := Petal.Adapters.Write_Cap (Pipes (Stage).Adapter);

            --  Output_Cap is the pipe's writer, which the command was
            --  bound to: its standard output, and any output stream
            --  argument that defaulted to it.

            for Cap of Caps (1 .. Cap_Count) loop
               if Cap = Output_Cap then
                  Cap := Write;
               end if;
            end loop;
            Output_Cap := Write;
            Ok := True;
         end Start_Adapter;

         ---------------
         -- Start_Job --
         ---------------

         procedure Start_Job is
            J           : Job_Record renames Job.all;
            Have_Bank   : Boolean := False;
            No_Releases : Petal.Runners.Release_Array (1 .. 0);

            procedure Undo;
            --  The job couldn't be started: end what was started, and
            --  release what petal got for it.

            ----------
            -- Undo --
            ----------

            procedure Undo is
            begin
               if Have_Bank then
                  begin
                     J.Bank.Destroy;
                  exception
                     when Invocation_Error =>
                        null;
                  end;
                  J.Bank.Close;
               end if;
               if Endpoint /= Rose.Capabilities.Null_Capability then
                  Rose.System_Calls.Delete_Cap (Endpoint);
                  Endpoint := Rose.Capabilities.Null_Capability;
               end if;
               Release_Grants;
               Release_Command_Bank;
               Release_Network;
               Release_Command_Surface;
               Release_Command_Observer;
               Release_Servers_Of (H);
            end Undo;

         begin
            if Rose.System_Calls.Own_Bank.Cap
              = Rose.Capabilities.Null_Capability
            then
               Fail ("cannot start a job: petal has no bank");
               Undo;
               return;
            end if;

            if not Own_Bank_Open then
               Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
               Own_Bank_Open := True;
            end if;

            if not Petal.Runners.Available then
               Fail ("too many stages and jobs running");
               Undo;
               return;
            end if;

            --  The command is in the job's bank.

            begin
               declare
                  Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                          Own_Bank.Create_Sub_Bank (0, 0);
               begin
                  if Sub.Bank_Cap /= Rose.Capabilities.Null_Capability then
                     J.Bank.Open (Sub.Bank_Cap);
                     Have_Bank := True;
                  end if;
               end;
               if Have_Bank then
                  Endpoint := Client.Launch_Command (J.Bank.Bank_Cap);
               end if;
            exception
               when Invocation_Error =>
                  null;
            end;

            if not Have_Bank
              or else Endpoint = Rose.Capabilities.Null_Capability
            then
               Fail ("cannot launch");
               Undo;
               return;
            end if;

            --  The runner has the command's endpoint, makes the launch
            --  call in petal's place, and reports the end with the job's
            --  identifier.

            Runner :=
              Petal.Runners.Start
                (Endpoint   => Endpoint,
                 Words      =>
                   Petal.Runners.Word_Array (Data (0 .. Word_Count - 1)),
                 Caps       => Caps (1 .. Cap_Count),
                 Buffer     => Argument_Buffer,
                 Releases   => No_Releases,
                 Identifier => J.Identifier);
            Endpoint := Rose.Capabilities.Null_Capability;

            --  The Hosts and Services for the command's words go with the
            --  job, and so do the grants, the bank and the surface in
            --  Job.Held.

            J.Network_Count := 0;
            for Value of Values loop
               if Value.Network then
                  J.Network_Count := J.Network_Count + 1;
                  J.Network (J.Network_Count) := Value.Cap;
                  Value.Network := False;
               end if;
            end loop;

            J.Started := True;
         end Start_Job;

      begin
         for Index in 1 .. Item.Argument_Count loop
            declare
               Argument : Argument_Record renames Item.Arguments (Index);
            begin
               case Argument.Place is
                  when Word_Place =>
                     Data (Argument.Index) := Values (Index).Word;
                     Word_Count :=
                       Natural'Max (Word_Count, Argument.Index + 1);
                  when List_Place =>
                     Data (Argument.Count_Word) :=
                       Rose.Words.Word (List_Count);
                     Word_Count :=
                       Natural'Max (Word_Count, Argument.Count_Word + 1);
                  when Item_Place =>
                     null;
                  when Cap_Place =>
                     Caps (Argument.Index + 1) :=
                       (if Is_Output_Stream (Item, Argument)
                          and then Argument.As_Interface
                        then Output_Writer
                        elsif Is_Output_Stream (Item, Argument)
                        then Output_Cap
                        else Values (Index).Cap);
                     Cap_Count := Natural'Max (Cap_Count, Argument.Index + 1);

                     --  The Interrupt of the command that serves it, for
                     --  a front end to give the console (#1579).

                     if Argument.Has_Interrupt then
                        Caps (Argument.Interrupt_Cap + 1) :=
                          Values (Index).Interrupt;
                        Cap_Count :=
                          Natural'Max (Cap_Count, Argument.Interrupt_Cap + 1);
                     end if;

                     --  Which interface of a list the cap is for (ADR
                     --  0012, section 6).

                     if Argument.Has_Selector then
                        Data (Argument.Selector_Word) :=
                          Values (Index).Selector;
                        Word_Count :=
                          Natural'Max (Word_Count, Argument.Selector_Word + 1);
                     end if;
               end case;
            end;
         end loop;

         for Stream of Item.Streams (1 .. Item.Stream_Count) loop
            Caps (Stream.Cap_Index + 1) :=
              (case Stream.Kind is
                  when Input_Stream  => Input_Cap,
                  when Output_Stream => Output_Cap,
                  when Error_Stream  => Rose.Standard_Streams.Standard_Error);
            Cap_Count := Natural'Max (Cap_Count, Stream.Cap_Index + 1);
         end loop;

         --  The caps of the command's other roles, which petal has
         --  itself (#460).

         if Sudo'Length > 0 then
            Warn_Unneeded;
         end if;

         --  Only a command that draws on a surface can go in the toolbar
         --  (ADR 0058, section 7).

         if Place.In_Toolbar
           and then not (for some Role of
                           Item.Role_Caps (1 .. Item.Role_Cap_Count) =>
                             Role.Kind = Surface_Service_Cap)
           and then not Failed
         then
            Error ("toolbar: " & Command_Name & " draws on no surface");
            Failed := True;
         end if;

         --  A command that sends petal lines runs only in the background:
         --  in the foreground, petal would wait for it, and not answer its
         --  lines (ADR 0063, section 8; #1720).

         if Job = null
           and then (for some Role of
                       Item.Role_Caps (1 .. Item.Role_Cap_Count) =>
                         Role.Kind = Interpreter_Service_Cap)
         then
            Fail ("sends petal lines, so it runs only in the background");
         end if;

         for Role of Item.Role_Caps (1 .. Item.Role_Cap_Count) loop
            if Binding_Of (Role) > 0 then

               --  A role that "with" gives, from its command (#2228).

               Caps (Role.Cap_Index + 1) := Bound_Caps (Binding_Of (Role));
            else
               case Role.Kind is
                  when Create_Endpoint_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       Rose.System_Calls.Create_Endpoint_Capability;
                  when Delete_Cap =>

                     --  The role is retired (#1023): a command that still
                     --  declares it is given a null cap.

                     Caps (Role.Cap_Index + 1) :=
                       Rose.Capabilities.Null_Capability;
                  when Rescind_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       Rose.System_Calls.Rescind_Cap_Capability;
                  when Find_Command_Cap =>
                     Caps (Role.Cap_Index + 1) := Commands_Cap;
                  when Console_Cap =>
                     if Job /= null then
                        Fail ("has the console, which a background job can't"
                              & " have");
                     end if;
                     if Terminal_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no console to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Terminal_Cap;
                     Gave_Console := True;
                  when Clock_Service_Cap =>
                     if Clock_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no clock to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Clock_Cap;
                  when Timer_Service_Cap =>
                     if Timer_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no timer to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Timer_Cap;
                  when Create_Signal_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       Rose.System_Calls.Create_Signal_Capability;
                  when Handle_Signal_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       Rose.System_Calls.Handle_Signal_Capability;
                  when Storage_Service_Cap =>
                     Caps (Role.Cap_Index + 1) := New_Command_Bank;
                  when Package_State_Cap =>

                     --  A package's command gets its major's state (ADR
                     --  0077, section 9; #2078), a base command its
                     --  package's.

                     Caps (Role.Cap_Index + 1) :=
                       Petal.Session.Package_State
                         (Value (Item, Item.Package_Name),
                          Petal.Session.Package_Major
                            (Value (Item, Item.Package_Name),
                             Value (Item, Item.Version)));
                     if Caps (Role.Cap_Index + 1)
                       = Rose.Capabilities.Null_Capability
                     then
                        Fail ("petal has no package state to give the"
                              & " command");
                     end if;
                  when Package_Library_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       Petal.Session.Package_Library
                         (Value (Item, Item.Package_Name),
                          Petal.Session.Package_Major
                            (Value (Item, Item.Package_Name),
                             Value (Item, Item.Version)));
                     if Caps (Role.Cap_Index + 1)
                       = Rose.Capabilities.Null_Capability
                     then
                        Fail
                          ("petal has no package library to give the command");
                     end if;
                  when Previous_Package_State_Cap =>

                     --  The newest older major's state, read-only, or the
                     --  null directory (ADR 0077, section 9; #2084).

                     Caps (Role.Cap_Index + 1) :=
                       Petal.Session.Previous_Package_State
                         (Value (Item, Item.Package_Name),
                          Petal.Session.Package_Major
                            (Value (Item, Item.Package_Name),
                             Value (Item, Item.Version)));
                     if Caps (Role.Cap_Index + 1)
                       = Rose.Capabilities.Null_Capability
                     then
                        Fail ("petal has no previous package state to give"
                              & " the command");
                     end if;
                  when Library_Role_Cap =>

                     --  A library role gives another package's directory in
                     --  the library, as Package_Library gives the command's
                     --  own: read-only, or the null directory if the package
                     --  has nothing there (ADR 0062, section 3). A role
                     --  that names a major gets that major's directory, if
                     --  the system's layer has it (#2078).

                     Caps (Role.Cap_Index + 1) :=
                       Petal.Session.Package_Library
                         (Value (Item, Role.Library),
                          Value (Item, Role.Major));
                     if Caps (Role.Cap_Index + 1)
                       = Rose.Capabilities.Null_Capability
                     then
                        Fail ("petal has no library to give the command for "
                              & Value (Item, Role.Library));
                     end if;
                  when Current_Directory_Cap | Current_Fixed_Directory_Cap
                     | Current_Writable_Directory_Cap
                  =>

                     --  The current directory, narrowed to the view the role
                     --  asks for. A writable one can't be had in a fixed
                     --  directory, as for a Writable_Directory argument
                     --  (ADR 0045, section 2).

                     declare
                        Found : Boolean;
                     begin
                        Petal.Session.Current_Grant
                          ((case Role.Kind is
                              when Current_Directory_Cap =>
                                 Petal.Session.Read_Only_View,
                              when Current_Fixed_Directory_Cap =>
                                 Petal.Session.Fixed_View,
                              when others =>
                                 Petal.Session.Writable_View),
                           Caps (Role.Cap_Index + 1), Found);
                        if not Found then
                           Fail
                             (if Petal.Session.Current_Directory_Name = ""
                              then "there is no current directory to give"
                                & " the command"
                              elsif Role.Kind /= Current_Directory_Cap
                                and then
                                  Petal.Session.Current_Directory_Is_Read_Only
                              then "the command writes to the current"
                                & " directory, which is read-only"
                              elsif Role.Kind = Current_Writable_Directory_Cap
                                and then
                                  Petal.Session.Current_Directory_Is_Fixed
                              then "the command writes to the current"
                                & " directory, which is fixed"
                              else Petal.Session.Path_Error);
                        end if;
                     end;
                  when Named_Directories_Cap =>

                     --  The session's names server (#1396), which petal
                     --  starts the first time. It answers whatever petal is
                     --  doing, so a background job has the role too.

                     Caps (Role.Cap_Index + 1) := Names_Service;
                     if Caps (Role.Cap_Index + 1)
                       = Rose.Capabilities.Null_Capability
                     then
                        Fail ("petal has no names server to give the command");
                     end if;
                  when Remote_Hosts_Service_Cap =>
                     if Hosts_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no network to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Hosts_Cap;
                  when Status_Service_Cap =>
                     if Status_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no network to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Status_Cap;
                  when Resolver_Service_Cap =>
                     if Resolver_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no resolver to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Resolver_Cap;
                  when Http_Service_Cap =>
                     if Http_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no http to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Http_Cap;
                  when Zone_Service_Cap =>

                     --  Without a zone, the command's local time is UTC, so
                     --  it is given the null cap, and not refused (#2158).

                     Caps (Role.Cap_Index + 1) := Petal.Zones.Session_Zone;
                  when Zones_Service_Cap =>
                     Caps (Role.Cap_Index + 1) := Petal.Zones.Zones;
                  when Installed_Service_Cap =>

                     --  Without packages, the command is given the null
                     --  cap, as for Random_Service (#2078).

                     Caps (Role.Cap_Index + 1) :=
                       Petal.Session.Packages_Installed;
                  when Random_Service_Cap =>

                     --  Without the random driver, the command is given
                     --  the null cap, and not refused: it says what it
                     --  can't do without random bytes (#1874).

                     Caps (Role.Cap_Index + 1) := Random_Cap;
                  when Sink_Service_Cap =>

                     --  As for Random_Service: null without random.

                     Caps (Role.Cap_Index + 1) := Sink_Cap;
                  when User_Packages_Cap =>

                     --  Without packages, null, as for Installed_Service:
                     --  florist says it can't install (#2083).

                     Caps (Role.Cap_Index + 1) := User_Layer_Cap;
                  when System_Statistics_Service_Cap =>
                     if Stats_Cap = Rose.Capabilities.Null_Capability then
                        Fail ("petal has no statistics to give the command");
                     end if;
                     Caps (Role.Cap_Index + 1) := Stats_Cap;
                  when Session_Observer_Service_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       New_Command_Observer (Session_Scope);
                  when User_Observer_Service_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       New_Command_Observer (User_Scope);
                  when Session_Tracer_Service_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       New_Command_Observer (Session_Scope, Tracer => True);
                  when User_Tracer_Service_Cap =>
                     Caps (Role.Cap_Index + 1) :=
                       New_Command_Observer (User_Scope, Tracer => True);
                  when Window_Service_Cap =>

                     --  Null when the console has no display server, which
                     --  the command says (#1270).

                     Caps (Role.Cap_Index + 1) := Windows_Cap;
                  when Surface_Service_Cap =>

                     --  Null when the console has no display server, which
                     --  the command says (#1330). A command that petal has
                     --  refused gets none, so no tile opens for it (#1720).

                     Caps (Role.Cap_Index + 1) :=
                       (if Failed then Rose.Capabilities.Null_Capability
                        else New_Command_Surface);
                  when Interpreter_Service_Cap =>

                     --  Petal's own interpreter, the object that runs only
                     --  background lines, which a toolbar button sends its
                     --  line to (ADR 0063, section 8; #1720).

                     Caps (Role.Cap_Index + 1) :=
                       Petal_Interpreter.Command_Interpreter_Cap;
                  when Screen_Service_Cap | Cap_Set_Service_Cap
                     | Replace_Process_Cap
                  =>
                     Caps (Role.Cap_Index + 1) :=
                       Rose.Capabilities.Null_Capability;
                  when Other_Role_Cap =>

                     --  An optional role is asked for only if sudo named its
                     --  category, and is otherwise the null cap, which the
                     --  command checks for (ADR 0021, section 3).

                     if Is_Categorised (Role)
                       and then Role.Optional
                       and then not Petal.Privileges.Covered
                                      (Sudo, Value (Item, Role.Category))
                     then
                        Caps (Role.Cap_Index + 1) :=
                          Rose.Capabilities.Null_Capability;
                     elsif Is_Categorised (Role) then
                        Request_Role (Role, Caps (Role.Cap_Index + 1));
                     else
                        Fail ("petal cannot supply role "
                              & Value (Item, Role.Name));
                     end if;
               end case;
            end if;
            Cap_Count := Natural'Max (Cap_Count, Role.Cap_Index + 1);
         end loop;

         --  The manifest, which names everything by the command's
         --  signature (ADR 0052), then the string arguments, in order of
         --  their item numbers, then the strings of the list.

         Rose.Launch_Manifests.Clear (Manifest);
         Write_Manifest (Item, Cap_Count, Word_Count, Manifest);
         Rose.Launch_Manifests.Put_Item
           (Manifest, Argument_Buffer, Buffer_Last);
         if Rose.Launch_Manifests.Overflowed (Manifest)
           or else Buffer_Last = 0
         then
            Fail ("the arguments are too long");
         end if;

         for Item_Number in 1 .. Item.Argument_Count loop
            for Index in 1 .. Item.Argument_Count loop
               if Item.Arguments (Index).Place = Item_Place
                 and then Item.Arguments (Index).Index = Item_Number
               then
                  if Item.Arguments (Index).Is_View then
                     Add_Item (View_Text (1 .. View_Length));
                  elsif Values (Index).From_Line then
                     Add_Item (Line (Values (Index).Text.First
                                     .. Values (Index).Text.Last));
                  else
                     Add_Item (Value (Item, Values (Index).Text));
                  end if;
               end if;
            end loop;
         end loop;

         for I in 1 .. List_Count loop
            Add_Item (Line (List_Words (I).First .. List_Words (I).Last));
         end loop;

         if Failed then
            End_Render;
            Release_Grants;
            Release_Command_Bank;
            Release_Network;
            Release_Command_Surface;
            Release_Command_Observer;
            Release_Servers_Of (H);
            return;
         end if;

         Rose.Trace.Event ("arguments bound");

         --  A stage before the last binds the rest of the pipeline, whose
         --  last stage starts this one. Once the stage after this one has
         --  ended, this one has nobody to write to: its pipe is closed,
         --  and petal waits for it (ADR 0055, section 3).

         if To_Pipe then
            Run_Stage (Line, Stage + 1, Start'Access, Job);

            --  In the background, a stage that started runs on: its
            --  runner reports its end, and what petal got for it stays
            --  with the job (#1723).

            if Job /= null and then Started and then not Pipeline_Aborted
            then
               Keep_Stage;
               return;
            end if;

            if Started and then not Pipeline_Aborted then
               declare
                  Closed : Boolean;
               begin
                  Close_Reader (Stage);
                  Petal.Runners.Wait (Runner, Params, Argument_Buffer, Closed);
                  Petal.Timing.Stage_Ended (Stage);
                  Runner := Petal.Runners.No_Runner;
                  Rose.Trace.Event ("stage ended");
                  Finish
                    (Params,
                     Output_Closed =>
                       Closed
                       and then not Params.Control.Flags
                                      (Rose.Invocation.Error));
               end;
            end if;

            --  A stage of an aborted pipeline in the foreground ends with
            --  the bank, and nobody waits for it.

            if Runner /= Petal.Runners.No_Runner and then Job = null then
               Petal.Runners.Abandon (Runner);
            end if;
            if Endpoint /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Endpoint);
            end if;
            Release_Grants;
            Release_Command_Bank;
            Release_Network;
            Release_Command_Surface;
            Release_Command_Observer;
            Release_Servers_Of (H);
            return;
         end if;

         --  The last stage of a background pipeline starts the stages
         --  before it, and then itself, through a runner, as they are
         --  started (#1723).

         if Job /= null and then Stage > 0 then
            declare
               Ok : Boolean;
            begin
               Start (Ok);
               if not Ok then
                  Abort_Pipeline;
                  if Endpoint /= Rose.Capabilities.Null_Capability then
                     Rose.System_Calls.Delete_Cap (Endpoint);
                  end if;
                  End_Render;
                  Release_Grants;
                  Release_Command_Bank;
                  Release_Network;
                  Release_Command_Surface;
                  Release_Command_Observer;
                  Release_Servers_Of (H);
                  return;
               end if;
            end;
            Pipeline_Started := True;
            Keep_Stage;
            return;
         end if;

         --  The last stage of a pipeline starts the stages before it, in
         --  order, and then runs as a command on its own does.

         if Start_Before /= null then
            declare
               Ok : Boolean;
            begin
               Start_Before (Ok);
               if not Ok then
                  Abort_Pipeline;
                  End_Render;
                  Release_Grants;
                  Release_Command_Bank;
                  Release_Network;
                  Release_Command_Surface;
                  Release_Command_Observer;
                  Release_Servers_Of (H);
                  return;
               end if;
            end;
            Pipeline_Started := True;
         end if;

         --  A background job starts, and petal goes on (#142).

         if Job /= null and then Stage = 0 then
            Start_Job;
            return;
         end if;

         Petal.Timing.Charge (Stage, Command_Name);
         begin
            Client.Launch_Command_With_Interrupt
              (Bank      =>
                 (if Serving = 0 then Rose.System_Calls.Own_Bank.Cap
                  else New_Server_Bank (H)),
               Endpoint  => Endpoint,
               Interrupt => Interrupt);
         exception
            when Invocation_Error =>
               Endpoint := Rose.Capabilities.Null_Capability;
               Interrupt := Rose.Capabilities.Null_Capability;
         end;
         Petal.Timing.Stop_Charging;
         Rose.Trace.Event ("launched");
         if Endpoint = Rose.Capabilities.Null_Capability then
            if Interrupt /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Interrupt);
            end if;
            Fail ("cannot launch");
            if Stage > 0 then
               Pipeline_Completed := False;
            end if;
            End_Render;
            Release_Grants;
            Release_Command_Bank;
            Release_Network;
            Release_Command_Surface;
            Release_Command_Observer;
            Release_Servers_Of (H);
            return;
         end if;

         --  Ctrl-C reaches the command, and only while it runs in the
         --  foreground (ADR 0006, section 4; #1076). For a pipeline, this
         --  is its last stage: when it ends, the pipeline's teardown
         --  ends the rest.

         Set_Interrupt (Interrupt);
         Send_Call (Params, Endpoint);
         Set_Interrupt (Rose.Capabilities.Null_Capability);
         Petal.Timing.Stage_Ended (Stage);
         Rose.Trace.Event ("reply received");
         End_Render;
         Finish (Params);

         --  A command that serves an interpreter completes with it, and
         --  prompt reads the user's lines for it at the console, until
         --  the user ends them. Petal then ends the command, with its
         --  bank (#1632).

         if Serving > 0 and then not Failed then
            declare
               Interpreter : constant Rose.Capabilities.Capability :=
                 Rose.Invocation.Sent_Cap
                   (Params,
                    Rose.Invocation.Capability_Index
                      (Item.Results (Serving).Cap_Index));
            begin
               if Interpreter /= Rose.Capabilities.Null_Capability then
                  if H.Server_Count > 0 then
                     H.Server_Caps (H.Server_Count) := Interpreter;
                  end if;
                  if Stage > 0 then
                     Fail ("completed with an interpreter, which can't end"
                           & " a pipeline");
                  else
                     Run_Prompt (Interpreter, Interrupt);
                  end if;
               end if;
            end;
         end if;

         Rose.System_Calls.Delete_Cap (Interrupt);
         Rose.System_Calls.Delete_Cap (Endpoint);
         Release_Grants;
         Release_Command_Bank;
         Release_Network;
         Release_Command_Surface;
         Release_Command_Observer;
         Release_Servers_Of (H);
      end;
   end Launch;

   -------------------
   -- List_Commands --
   -------------------

   procedure List_Commands
     (Prefix  : String;
      Process : not null access procedure (Name : String))
   is
      procedure Offer (Name : String);
      --  Process Name if it starts with Prefix.

      -----------
      -- Offer --
      -----------

      procedure Offer (Name : String) is
      begin
         if Name'Length >= Prefix'Length
           and then Name (Name'First .. Name'First + Prefix'Length - 1)
                      = Prefix
         then
            Process (Name);
         end if;
      end Offer;

   begin
      Offer ("cancel");
      Offer ("cd");
      Offer ("columns");
      Offer ("jobs");
      Offer ("logout");
      Offer ("profile");
      Offer ("pwd");
      Offer ("run");
      Offer ("sign-out");
      Offer ("sudo");
      Offer ("time");
      Offer ("toolbar");
      Offer ("wait");
      Offer ("with");

      --  The registry's names in order, from the first that is Prefix or
      --  after it, until one doesn't start with Prefix.

      declare
         Position : Positive := Registry.First_Position (Prefix);
      begin
         loop
            declare
               Name : constant String := Registry.Name_At (Position);
            begin
               exit when Name = ""
                 or else Name'Length < Prefix'Length
                 or else Name (Name'First .. Name'First + Prefix'Length - 1)
                           /= Prefix;
               Process (Name);
               Position := Position + 1;
            end;
         end loop;
      exception
         when Invocation_Error =>
            null;
      end;
   end List_Commands;

   ---------------
   -- List_Jobs --
   ---------------

   procedure List_Jobs is
   begin
      for Job of Jobs loop
         Ada_Text_IO.Put_Line
           (Job.Name (1 .. Job.Name_Length) & "  "
            & Job.Line (1 .. Job.Line_Length));
      end loop;
   end List_Jobs;

   ------------------
   -- List_Options --
   ------------------

   procedure List_Options
     (Command : String;
      Prefix  : String;
      Process : not null access procedure
        (Name        : String;
         Takes_Value : Boolean))
   is
      Client     : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Launch_Cap : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;

      procedure Offer (Name : String; Takes_Value : Boolean);
      --  Process Name if it starts with Prefix.

      -----------
      -- Offer --
      -----------

      procedure Offer (Name : String; Takes_Value : Boolean) is
      begin
         if Name'Length >= Prefix'Length
           and then Name (Name'First .. Name'First + Prefix'Length - 1)
                      = Prefix
         then
            Process (Name, Takes_Value);
         end if;
      end Offer;

   begin
      begin
         declare
            Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                      Registry.Find (Lower (Command));
         begin
            Launch_Cap := Found.Launch_Cap;
         end;
      exception
         when Invocation_Error =>
            return;
      end;

      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Client, Launch_Cap);
      Read_Signature (Client, Current);
      Rose.Interfaces.Processes.Launch.Client.Close (Client);

      if not Current.Valid then
         return;
      end if;

      --  The options as help writes them (Rose.Command_Signatures.Help):
      --  every argument but a list and a view, by its name in lower case
      --  with "-" for "_". A Boolean one is given as no-NAME too, which
      --  is offered only once "no-" is typed.

      for Argument of Current.Arguments (1 .. Current.Argument_Count) loop
         if Argument.Of_Type /= String_List_Type
           and then not Argument.Is_View
         then
            declare
               Name : String := Lower (Value (Current, Argument.Name));
            begin
               for Ch of Name loop
                  if Ch = '_' then
                     Ch := '-';
                  end if;
               end loop;

               Offer (Name, Argument.Of_Type /= Boolean_Type);
               if Argument.Of_Type = Boolean_Type
                 and then Prefix'Length >= 3
                 and then Prefix (Prefix'First .. Prefix'First + 2) = "no-"
               then
                  Offer ("no-" & Name, False);
               end if;
            end;
         end if;
      end loop;

      Offer ("help", False);
      Offer ("version", False);
   exception
      when Invocation_Error =>
         Rose.Interfaces.Processes.Launch.Client.Close (Client);
   end List_Options;

   -----------
   -- Lower --
   -----------

   function Lower (Text : String) return String is
      Result : String := Text;
   begin
      for Ch of Result loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;
      return Result;
   end Lower;


   -------------------
   -- Names_Service --
   -------------------

   function Names_Service return Rose.Capabilities.Capability is
      Endpoint  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Admin_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Names_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
   begin
      if Petal.Session.Names_Server /= Rose.Capabilities.Null_Capability then
         return Petal.Session.Names_Server;
      end if;

      declare
         Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Registry.Find ("names");
      begin
         Endpoint := Found.Launch_Command (Rose.System_Calls.Own_Bank.Cap);
      end;

      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      Rose.Core.Names_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
         Admin           => Admin_Cap,
         Names           => Names_Cap);
      Rose.System_Calls.Delete_Cap (Endpoint);

      if Admin_Cap = Rose.Capabilities.Null_Capability
        or else Names_Cap = Rose.Capabilities.Null_Capability
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      Petal.Session.Set_Names_Server (Admin_Cap, Names_Cap);
      return Names_Cap;
   exception
      when Invocation_Error =>
         if Endpoint /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Endpoint);
         end if;
         return Rose.Capabilities.Null_Capability;
   end Names_Service;

   ---------------------
   -- New_Server_Bank --
   ---------------------

   function New_Server_Bank
     (H : in out Held_Resources)
      return Rose.Capabilities.Capability
   is
   begin
      if H.Server_Count = Max_Servers
        or else Rose.System_Calls.Own_Bank.Cap
                  = Rose.Capabilities.Null_Capability
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      if not Own_Bank_Open then
         Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
         Own_Bank_Open := True;
      end if;

      declare
         Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                 Own_Bank.Create_Sub_Bank (0, 0);
      begin
         if Sub.Bank_Cap = Rose.Capabilities.Null_Capability then
            return Rose.Capabilities.Null_Capability;
         end if;
         H.Server_Count := H.Server_Count + 1;
         H.Server_Banks (H.Server_Count).Open (Sub.Bank_Cap);
         H.Server_Caps (H.Server_Count) := Rose.Capabilities.Null_Capability;
         H.Server_Interrupts (H.Server_Count) :=
           Rose.Capabilities.Null_Capability;
      end;
      return H.Server_Banks (H.Server_Count).Bank_Cap;
   exception
      when Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end New_Server_Bank;

   ---------------------
   -- Next_Identifier --
   ---------------------

   function Next_Identifier return Rose.Objects.Capability_Identifier is
   begin
      loop
         Last_Identifier :=
           (if Last_Identifier = Rose.Objects.Capability_Identifier'Last
            then 1 else Last_Identifier + 1);
         exit when not Jobs.Contains (Last_Identifier)
           and then not Stage_Jobs.Contains (Last_Identifier);
      end loop;
      return Last_Identifier;
   end Next_Identifier;

   --------------------
   -- Read_Signature --
   --------------------

   procedure Read_Signature
     (Client : in out Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Into   : in out Signature)
   is
      Last : Natural := 0;

      procedure Ask (Length : Positive);
      --  Ask exec for the metadata, lending the first Length bytes of
      --  Metadata, and set Last to as many as it wrote.

      ---------
      -- Ask --
      ---------

      procedure Ask (Length : Positive) is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Metadata (1 .. Length) := (others => ' ');
         Rose.System_Calls.Initialize_Send (Params, Client.Get_Metadata_Cap);
         Rose.System_Calls.Receive_Words (Params, 1);
         Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
         Params.Control.Flags (Rose.Invocation.Writable_Buffer) := True;
         Params.Buffer_Address := Metadata'Address;
         Params.Buffer_Length :=
           System.Storage_Elements.Storage_Count (Length);
         Rose.System_Calls.Invoke_Capability (Params);
         if Params.Control.Flags (Rose.Invocation.Error) then
            Last := 0;
         else
            Last := Natural'Min
              (Natural (Rose.System_Calls.Get_Word_32 (Params, 0)), Length);
         end if;
      end Ask;

   begin

      --  The metadata is read here, not through the client's Metadata,
      --  which reads it through petal's invocation buffer, a page:
      --  metadata can be longer, up to Rose.Limits.Max_Command_Metadata
      --  (#1904). Metadata is the call's buffer, and the pages lent are
      --  touched first, as Rose.System_Calls.Receive_Buffer touches the
      --  invocation buffer's, so that the kernel finds them mapped.
      --
      --  One page is lent first, and all of Metadata only if exec fills
      --  it: each page lent takes one of exec's shared page slots, and
      --  only a command with a long description, such as trellis, needs
      --  more than one.

      Ask (Rose.Limits.Page_Size);
      if Last = Rose.Limits.Page_Size then
         Ask (Metadata'Length);
      end if;
      Parse (Metadata (1 .. Last), Into);
      Rose.Trace.Event ("metadata read, bytes ", Last);
   end Read_Signature;

   ---------------------
   -- Release_Bank_Of --
   ---------------------

   procedure Release_Bank_Of (H : in out Held_Resources) is
   begin
      if not H.Have_Bank then
         return;
      end if;

      --  The bank is gone already if the session's bank was destroyed.

      begin
         H.Bank.Destroy;
      exception
         when Invocation_Error =>
            null;
      end;
      H.Bank.Close;
      H.Have_Bank := False;
   end Release_Bank_Of;

   -----------------------
   -- Release_Grants_Of --
   -----------------------

   procedure Release_Grants_Of (H : in out Held_Resources) is
      User : Rose.Interfaces.Users.User.Client.User_Client;
      --  A client of the session's User cap, which is not closed: the
      --  cap is the session's.
   begin
      if H.Grant_Count = 0 then
         return;
      end if;
      Rose.Interfaces.Users.User.Client.Open (User, Petal.Session.User_Cap);
      for I in 1 .. H.Grant_Count loop
         if Petal.Session.User_Cap /= Rose.Capabilities.Null_Capability then
            begin
               Rights.Finish (User, H.Grants (I));
            exception
               when Invocation_Error =>
                  null;
            end;
         end if;
         Rose.System_Calls.Delete_Cap (H.Granted_Caps (I));
      end loop;
      H.Grant_Count := 0;
   end Release_Grants_Of;

   -------------------------
   -- Release_Observer_Of --
   -------------------------

   procedure Release_Observer_Of (H : in out Held_Resources) is
   begin
      for Scope in Observer_Scope loop
         if H.Have_Observer (Scope) then
            begin
               H.Observers (Scope).Release;
            exception
               when Invocation_Error =>
                  null;
            end;

            --  Forget, not Close, which would release it again (see
            --  Release_Surface_Of).

            Rose.Interfaces.Processes.Observer.Client.Forget
              (H.Observers (Scope));
            H.Have_Observer (Scope) := False;
         end if;

         if H.Have_Tracer (Scope) then
            begin
               H.Tracers (Scope).Release;
            exception
               when Invocation_Error =>
                  null;
            end;
            Rose.Interfaces.Processes.Tracer.Client.Forget
              (H.Tracers (Scope));
            H.Have_Tracer (Scope) := False;
         end if;
      end loop;
   end Release_Observer_Of;

   ------------------------
   -- Release_Servers_Of --
   ------------------------

   procedure Release_Servers_Of (H : in out Held_Resources) is
   begin
      for Index in reverse 1 .. H.Server_Count loop

         --  The bank is gone already if the session's bank was destroyed.

         begin
            H.Server_Banks (Index).Destroy;
         exception
            when Invocation_Error =>
               null;
         end;
         H.Server_Banks (Index).Close;

         if H.Server_Caps (Index) /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (H.Server_Caps (Index));
            H.Server_Caps (Index) := Rose.Capabilities.Null_Capability;
         end if;

         if H.Server_Interrupts (Index) /= Rose.Capabilities.Null_Capability
         then
            Rose.System_Calls.Delete_Cap (H.Server_Interrupts (Index));
            H.Server_Interrupts (Index) := Rose.Capabilities.Null_Capability;
         end if;
      end loop;
      H.Server_Count := 0;
   end Release_Servers_Of;

   ------------------------
   -- Release_Surface_Of --
   ------------------------

   procedure Release_Surface_Of (H : in out Held_Resources) is
   begin
      if not H.Have_Surface then
         return;
      end if;

      begin
         H.Surface.Release;
      exception
         when Invocation_Error =>
            null;
      end;

      --  Forget, not Close: Close releases the surface again, which
      --  raises if the command released it first, as dial does when its
      --  window closes. In the foreground, Run_Command caught that, and
      --  reported it as the command failing; collecting a job, it ended
      --  petal.

      Rose.Interfaces.Screens.Surface.Client.Forget (H.Surface);
      H.Have_Surface := False;
   end Release_Surface_Of;

   ----------------
   -- Report_End --
   ----------------

   procedure Report_End
     (Identifier : Rose.Objects.Capability_Identifier;
      Status     : Rose.Words.Word;
      Message    : String;
      Failed     : Boolean;
      Closed     : Boolean)
   is
      Report : Job_End_Report;
   begin
      Report.Identifier := Identifier;
      Report.Status := Status;
      Report.Failed := Failed;
      Report.Closed := Closed;
      Report.Length := Natural'Min (Message'Length, Max_Job_Message);
      Report.Message (1 .. Report.Length) :=
        Message (Message'First .. Message'First + Report.Length - 1);
      Job_Ends.Put (Report);
      Petal.Serving.Notify;
   end Report_End;

   ---------------------
   -- Report_Prefixes --
   ---------------------

   procedure Report_Prefixes
     (Line     : String;
      Words    : Word_Array;
      Prefixes : Petal.Command_Lines.Prefix_Set;
      Result   : Petal.Command_Lines.Prefix_Result)
   is
      use all type Petal.Command_Lines.Prefix_Result;

      Bad : constant String :=
        (if Prefixes.Bad = 0 then ""
         else Line (Words (Prefixes.Bad).First .. Words (Prefixes.Bad).Last));
   begin
      case Result is
         when Prefixes_Read =>
            null;
         when Missing_Command =>
            if Lower (Bad) = "toolbar" then
               Error ("toolbar needs an end, a width and a command");
            elsif Lower (Bad) = "with" then
               Error ("with needs ROLE=COMMAND and a command");
            else
               Error ("sudo needs categories and a command");
            end if;
         when Bad_Side =>
            Error ("toolbar: the end is left or right, not '" & Bad & "'");
         when Bad_Width =>
            Error ("toolbar: the width is a number of pixels from 1 to"
                   & Petal.Command_Lines.Max_Toolbar_Width'Image
                   & ", not '" & Bad & "'");
         when Repeated_Prefix =>
            Error (Lower (Bad) & " is given twice");
         when Bad_Binding =>
            Error ("with: '" & Bad & "' isn't ROLE=COMMAND");
         when Too_Many_Bindings =>
            Error ("with: at most"
                   & Petal.Command_Lines.Max_Bindings'Image
                   & " roles, not '" & Bad & "' too");
         when Repeated_Role =>
            Error ("with: the role of '" & Bad & "' is given twice");
      end case;
   end Report_Prefixes;

   -------------------
   -- Reset_Console --
   -------------------

   procedure Reset_Console is
   begin
      Console.Enable_Line_Editing;
      Console.Enable_Echo;
      Console.Set_Attributes (Bold => False, Reverse_Video => False);
   exception
      when Invocation_Error =>
         Error ("cannot reset the console");
   end Reset_Console;

   ---------------
   -- Result_Of --
   ---------------

   function Result_Of
     (Item           : Signature;
      Interface_Name : String)
      return Natural
   is
   begin
      for Index in 1 .. Item.Result_Count loop
         if Value (Item, Item.Results (Index).Interface_Name)
           = Interface_Name
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Result_Of;

   ---------
   -- Run --
   ---------

   procedure Run (Line : String) is
      Words      : Word_Array;
      Count      : Natural;
      Background : Boolean := False;
      Given_Name : Slice := (1, 0);
      --  A last word that starts with & runs the command in the
      --  background, as the job that the rest of the word names (ADR
      --  0002, section 8, as amended by #142).

      function Word_Text (Index : Positive) return String
      is (Line (Words (Index).First .. Words (Index).Last));

      function First_Word return String is (Lower (Word_Text (1)));

      function Is_Built_In (Name : String) return Boolean
      is (Name = "cd" or else Name = "pwd" or else Name = "jobs"
          or else Name = "wait" or else Name = "cancel"
          or else Name = "columns"
          or else Name = "run" or else Name = "sign-out");

      procedure Start
        (Command  : Word_Array;
         Length   : Natural;
         Sudo     : String;
         Place    : Surface_Place;
         Pipeline : Boolean := False;
         Bound    : Petal.Command_Lines.Binding_Set :=
           Petal.Command_Lines.No_Bindings);
      --  Run the command that is Command (1 .. Length), in the
      --  background if Background, or the pipeline that is Words
      --  (1 .. Count) if Pipeline (#1723), with the roles that Bound
      --  gives (#2228).

      -----------
      -- Start --
      -----------

      procedure Start
        (Command  : Word_Array;
         Length   : Natural;
         Sudo     : String;
         Place    : Surface_Place;
         Pipeline : Boolean := False;
         Bound    : Petal.Command_Lines.Binding_Set :=
           Petal.Command_Lines.No_Bindings)
      is
         function Image (N : Positive) return String;

         function Job_Name return String;
         --  The name given after &, or else the command's name, with a
         --  number after it if a job has that name already.

         function Valid_Name (Name : String) return Boolean
         is (Name'Length in 1 .. Max_Job_Name
             and then (for all Ch of Name =>
                         Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                           | '-' | '_' | '.'));

         -----------
         -- Image --
         -----------

         function Image (N : Positive) return String is
            Text : constant String := N'Image;
         begin
            return Text (Text'First + 1 .. Text'Last);
         end Image;

         --------------
         -- Job_Name --
         --------------

         function Job_Name return String is
            Base : constant String :=
              Lower (Line (Command (1).First
                           .. Natural'Min
                             (Command (1).Last,
                              Command (1).First + Max_Job_Name - 5)));
         begin
            if Given_Name.Last >= Given_Name.First then
               return Line (Given_Name.First .. Given_Name.Last);
            elsif Find_Job (Base) = null then
               return Base;
            end if;
            for N in 2 .. Positive'Last loop
               if Find_Job (Base & "-" & Image (N)) = null then
                  return Base & "-" & Image (N);
               end if;
            end loop;
            return Base;
         end Job_Name;

      begin
         if not Background then
            if Pipeline then
               Run_Pipeline (Line, Words, Count);
            else
               Run_Command
                 (Line, Command, Length, Sudo, Place => Place,
                  Bound => Bound);
            end if;
            return;
         end if;

         declare
            Name  : constant String := Job_Name;
            Text  : constant String :=
              Line (Words (1).First .. Words (Count).Last);
            Shown : constant Natural :=
              Natural'Min (Text'Length, Max_Job_Line);
            Job   : Job_Access;
         begin
            if not Valid_Name (Name) then
               Error ("'" & Name & "' can't name a job: use up to"
                      & Max_Job_Name'Image
                      & " letters, digits, '-', '_' and '.'");
               return;
            elsif Find_Job (Name) /= null then
               Error ("there is a job " & Name & " already");
               return;
            end if;

            Job := new Job_Record;
            Job.Name (1 .. Name'Length) := Name;
            Job.Name_Length := Name'Length;
            Job.Line (1 .. Shown) :=
              Text (Text'First .. Text'First + Shown - 1);
            Job.Line_Length := Shown;
            Job.Identifier := Next_Identifier;

            if Pipeline then
               Run_Pipeline (Line, Words, Count, Job);
            else
               Run_Command
                 (Line, Command, Length, Sudo, Job => Job, Place => Place,
                  Bound => Bound);
            end if;

            if Job.Started then
               Jobs.Insert (Job.Identifier, Job);
               Ada_Text_IO.Put_Line (Name & ": started");
            else
               Free (Job);
            end if;
         end;
      end Start;

   begin
      Line_Interrupted := False;
      --  The jobs that have ended are reported before the line runs,
      --  whether it was typed or is from a script (#142).

      Collect_Jobs;

      Split (Line, Words, Count);
      if Count = 0 then
         return;
      end if;

      declare
         Last   : constant Slice := Words (Count);
         Quoted : constant Boolean :=
           Last.First > Line'First and then Line (Last.First - 1) = '"';
      begin
         if not Quoted
           and then Last.Last >= Last.First
           and then Line (Last.First) = '&'
         then
            Background := True;
            Given_Name := (Last.First + 1, Last.Last);
            Count := Count - 1;
         end if;
      end;

      if Background and then Count = 0 then
         Error ("missing command before &");
         return;
      end if;

      --  profile COMMAND... runs the rest of the line as time does, with
      --  one account for it that has a trace, and then writes where the
      --  time went as a tree: the calls that servers served for it, and
      --  the calls that they made, by endpoint (ADR 0081, section 7;
      --  #2414). Without accounts, inside time or another profile, or
      --  while the kernel can't keep a trace, petal says so and runs the
      --  line without one.

      if First_Word = "profile" then
         if Count < 2 or else Word_Text (2) = "--help" then
            Ada_Text_IO.Put_Line ("Usage: profile COMMAND [ARGUMENT]...");
            Ada_Text_IO.Put_Line
              ("Run COMMAND, or a pipeline, and then show where its time"
               & " went, as a tree.");
         elsif Background then
            Error ("profile: a job in the background can't be profiled");
         elsif Clock_Cap = Rose.Capabilities.Null_Capability then
            Error ("profile: there is no clock");
         else
            if not Rose.Clock.Is_Open then
               Rose.Clock.Open (Clock_Cap);
            end if;

            declare
               Rest : constant String :=
                 Line (Words (1).Last + 1 .. Line'Last);
            begin
               if not Can_Time then
                  Warn ("profile: petal has no accounts here, so the line"
                        & " runs without a profile");
                  Run (Rest);
               elsif Petal.Timing.Is_Timing then
                  Warn ("profile: the line is already timed, so it runs"
                        & " without a profile");
                  Run (Rest);
               else
                  case Petal.Timing.Start_Profile (Accounting_Cap) is
                     when Petal.Timing.Profiling =>
                        Run (Rest);
                        Petal.Timing.Finish;
                     when Petal.Timing.Busy =>
                        Warn ("profile: the kernel can't keep a trace now,"
                              & " so the line runs without a profile");
                        Run (Rest);
                     when Petal.Timing.Refused =>
                        Warn ("profile: petal has no account for a trace,"
                              & " so the line runs without a profile");
                        Run (Rest);
                  end case;
               end if;
            end;
         end if;
         return;
      end if;

      --  time COMMAND... runs the rest of the line, a command or a
      --  pipeline with or without prefixes, and then says how long it
      --  took, by the clock's monotonic time (#1837). The rest of the
      --  line starts after "time", so that a quoted word keeps its quotes.
      --  With an Accounting_Service role, a table of each stage's time,
      --  calls and faults comes first, and then the time that other
      --  processes spent serving each stage, by what they served (ADR
      --  0081). A time inside another adds only its own line.

      if First_Word = "time" then
         if Count < 2 or else Word_Text (2) = "--help" then
            Ada_Text_IO.Put_Line ("Usage: time COMMAND [ARGUMENT]...");
            Ada_Text_IO.Put_Line
              ("Run COMMAND, or a pipeline, and then say how long it took.");
         elsif Background then
            Error ("time: a job in the background can't be timed");
         elsif Clock_Cap = Rose.Capabilities.Null_Capability then
            Error ("time: there is no clock");
         else
            if not Rose.Clock.Is_Open then
               Rose.Clock.Open (Clock_Cap);
            end if;

            declare
               use type Rose.Words.Word_64;
               Started   : constant Rose.Words.Word_64 :=
                 Rose.Clock.Monotonic;
               Breakdown : constant Boolean :=
                 Can_Time and then not Petal.Timing.Is_Timing;
            begin
               if Breakdown then
                  Petal.Timing.Start (Accounting_Cap);
               end if;
               Run (Line (Words (1).Last + 1 .. Line'Last));
               declare
                  Took : constant Rose.Words.Word_64 :=
                    Rose.Clock.Monotonic - Started;
               begin
                  if Breakdown then
                     Petal.Timing.Finish;
                  end if;
                  Ada_Text_IO.Put_Line ("took " & Seconds_Image (Took));
               end;
            end;
         end if;
         return;
      end if;

      --  An unquoted | makes a pipeline (ADR 0055).

      if (for some I in 1 .. Count =>
            Petal.Command_Lines.Is_Pipe (Line, Words (I)))
      then
         Start (Words, Count, "", In_Tile, Pipeline => True);
         return;
      end if;

      if Background and then Is_Built_In (First_Word) then
         Error (First_Word & " is built in, and can't run in the"
                & " background");
         return;
      end if;

      --  sudo CATEGORIES COMMAND [ARGUMENT]... runs the command with the
      --  authority of the categories, which are separated by commas
      --  (ADR 0021, section 2). toolbar END WIDTH COMMAND [ARGUMENT]...
      --  runs it with its surface in the display server's toolbar (ADR
      --  0058, section 7). with ROLE=COMMAND... COMMAND [ARGUMENT]... runs
      --  it with each ROLE given by its COMMAND (#2228). They are
      --  prefixes, which go before a command in any order.

      if First_Word = "sudo"
        and then (Count < 3 or else Word_Text (2) = "--help")
      then
         Ada_Text_IO.Put_Line
           ("Usage: sudo CATEGORIES COMMAND [ARGUMENT]...");
         Ada_Text_IO.Put_Line
           ("Run COMMAND with the authority of CATEGORIES, which are "
            & "separated by commas.");

      elsif First_Word = "toolbar"
        and then (Count < 4 or else Word_Text (2) = "--help")
      then
         Ada_Text_IO.Put_Line
           ("Usage: toolbar left|right WIDTH COMMAND [ARGUMENT]...");
         Ada_Text_IO.Put_Line
           ("Run COMMAND with its surface in the display server's "
            & "toolbar, WIDTH pixels wide, at its left or right end.");

      elsif First_Word = "with"
        and then (Count < 3 or else Word_Text (2) = "--help")
      then
         Ada_Text_IO.Put_Line
           ("Usage: with ROLE=SERVER... COMMAND [ARGUMENT]...");
         Ada_Text_IO.Put_Line
           ("Run COMMAND with each ROLE given by the cap that the command"
            & " SERVER completes with.");

      elsif First_Word = "sudo" or else First_Word = "toolbar"
        or else First_Word = "with"
      then
         declare
            use all type Petal.Command_Lines.Prefix_Result;
            Prefixes : Petal.Command_Lines.Prefix_Set;
            Result   : Petal.Command_Lines.Prefix_Result;
            Shifted  : Word_Array;
         begin
            Petal.Command_Lines.Read_Prefixes
              (Line, Words, 1, Count, Prefixes, Result);
            if Result /= Prefixes_Read then
               Report_Prefixes (Line, Words, Prefixes, Result);
            else
               for I in Prefixes.Command .. Count loop
                  Shifted (I - Prefixes.Command + 1) := Words (I);
               end loop;
               Start
                 (Shifted, Count - Prefixes.Command + 1,
                  (if Prefixes.Has_Sudo
                   then Line (Prefixes.Sudo.First .. Prefixes.Sudo.Last)
                   else ""),
                  Place_Of (Prefixes), Bound => Prefixes.Bindings);
            end if;
         end;

      --  cd and pwd are built in: the current directory is petal's own
      --  (#342, #343).

      elsif First_Word = "cd" then
         if Count > 2 then
            Error ("cd: too many arguments");
         elsif Count = 2 then
            Petal.Session.Change_Directory (Word_Text (2));
         else
            Petal.Session.Change_Directory
              ("//" & Petal.Session.Home_Name);
         end if;

      elsif First_Word = "pwd" then
         if Count > 1 then
            Error ("pwd: too many arguments");
         elsif Petal.Session.Current_Directory_Name = "" then
            Error ("pwd: there is no current directory");
         else
            Ada_Text_IO.Put_Line (Petal.Session.Current_Directory_Name);
         end if;

      --  jobs, wait and cancel are built in: the jobs are petal's own
      --  (#142).

      elsif First_Word = "jobs" then
         if Count > 1 then
            Error ("jobs: too many arguments");
         else
            List_Jobs;
         end if;

      elsif First_Word = "wait" then
         if Count > 2 then
            Error ("wait: too many arguments");
         elsif Count = 2 then
            Wait_For_Jobs (Word_Text (2));
         else
            Wait_For_Jobs ("");
         end if;

      elsif First_Word = "cancel" then
         if Count /= 2 then
            Error ("Usage: cancel NAME");
         else
            Cancel_Job (Word_Text (2));
         end if;

      --  columns is petal's own, and only ends a pipeline (#1403).

      elsif First_Word = "columns" then
         if Count = 2 and then Word_Text (2) = "--help" then
            Ada_Text_IO.Put_Line
              ("Usage: COMMAND | columns FIELD[,FIELD]...");
            Ada_Text_IO.Put_Line
              ("Show the fields FIELD, in that order, in the table that "
               & "COMMAND writes to the console.");
         else
            Error ("columns ends a pipeline, as list | columns name,size");
         end if;

      --  run is built in: a file's lines are petal's own, run as if typed
      --  here, so a cd in the file changes petal's current directory
      --  (#1642).

      elsif First_Word = "run" then
         if Count /= 2 then
            Error ("Usage: run FILE");
         elsif Run_Depth = Max_Run_Depth then
            Error ("run: files nested more than"
                   & Natural'Image (Max_Run_Depth) & " deep");
         else
            declare
               Found : Boolean;
            begin
               Run_Depth := Run_Depth + 1;
               Petal.Session.Run_File (Word_Text (2), Found);
               Run_Depth := Run_Depth - 1;
               if not Found then
                  Error ("run: no file at " & Word_Text (2));
               end if;
            exception
               when others =>
                  Run_Depth := Run_Depth - 1;
                  raise;
            end;
         end if;

      --  sign-out is built in: it ends the session signed in at the
      --  console, from any of its terminals, through the session's opener
      --  (#1715). logout ends only petal's own session, which in a window
      --  is the window's.

      elsif First_Word = "sign-out" then
         if Count > 1 then
            Error ("sign-out: too many arguments");
         elsif Windows_Cap = Rose.Capabilities.Null_Capability then
            Error ("sign-out: this console has no sign-in session to end;"
                   & " use logout");
         else
            declare
               Session : Rose.Interfaces.Screens.Session_Opener.Client
                 .Session_Opener_Client;
            begin
               Rose.Interfaces.Screens.Session_Opener.Client.Open
                 (Session, Windows_Cap);
               Rose.Interfaces.Screens.Session_Opener.Client.Sign_Out
                 (Session);
            exception
               when others =>
                  Error ("sign-out: the console can't end the session;"
                         & " use logout at its prompt");
            end;
         end if;

      else
         Start (Words, Count, "", In_Tile);
      end if;
   end Run;

   -----------------
   -- Run_Command --
   -----------------

   procedure Run_Command
     (Line         : String;
      All_Words    : Word_Array;
      All_Count    : Natural;
      Sudo         : String;
      Stage        : Natural := 0;
      Start_Before : access procedure (Started : out Boolean) := null;
      Job          : Job_Access := null;
      Place        : Surface_Place := In_Tile;
      Bound        : Petal.Command_Lines.Binding_Set :=
        Petal.Command_Lines.No_Bindings)
   is
      Words  : Word_Array;
      Count  : Natural := 0;
      Output : Redirection;
      Valid  : Boolean := True;
      --  The words of the command and its arguments, and where its
      --  output goes.

      function Word_Text (Index : Positive) return String
      is (Line (Words (Index).First .. Words (Index).Last));

      function Options_Last return Natural;
      --  The last word that can be an option: the one before "--", which
      --  ends the options (#379), or the last word if there is none.

      ------------------
      -- Options_Last --
      ------------------

      function Options_Last return Natural is
      begin
         for I in 2 .. Count loop
            if Word_Text (I) = "--" then
               return I - 1;
            end if;
         end loop;
         return Count;
      end Options_Last;

   begin
      declare
         Index : Positive := 1;
      begin
         while Index <= All_Count loop
            declare
               Word   : constant Slice := All_Words (Index);
               Text   : constant String := Line (Word.First .. Word.Last);
               Quoted : constant Boolean :=
                 Word.First > Line'First and then Line (Word.First - 1) = '"';
               Length : constant Natural :=
                 (if Quoted or else Text'Length = 0
                    or else Text (Text'First) /= '>'
                  then 0
                  elsif Text'Length > 1 and then Text (Text'First + 1) = '>'
                  then 2
                  else 1);
               --  The length of the operator that Text starts with.
            begin
               if Length = 0 then
                  Count := Count + 1;
                  Words (Count) := Word;
               elsif Index = 1 then
                  Error ("missing command before " & Text);
                  Valid := False;
               elsif Output.Kind /= Console_Output then
                  Error ("standard output is redirected more than once");
                  Valid := False;
               else
                  Output.Kind :=
                    (if Length = 2 then Append_Output else Replace_Output);
                  if Text'Length > Length then
                     Output.Target := (Word.First + Length, Word.Last);
                  elsif Index < All_Count then
                     Index := Index + 1;
                     Output.Target := All_Words (Index);
                  else
                     Error ("missing file name after " & Text);
                     Valid := False;
                  end if;
               end if;
            end;
            exit when not Valid;
            Index := Index + 1;
         end loop;
      end;

      if not Valid then
         return;
      end if;

      if Stage in 1 .. Stage_Count - 1
        and then Output.Kind /= Console_Output
      then
         Error ("only the last command of a pipeline can redirect its"
                & " output");
         return;
      end if;

      declare
         Name       : constant String := Lower (Word_Text (1));
         Client     : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
         Launch_Cap : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      begin
         Rose.Trace.Event ("run " & Name);

         --  The registry answers a name it doesn't have with the null
         --  cap.

         begin
            declare
               Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                 Registry.Find (Name);
            begin
               Launch_Cap := Found.Launch_Cap;
            end;
         exception
            when Invocation_Error =>
               Launch_Cap := Rose.Capabilities.Null_Capability;
         end;
         Rose.Trace.Event ("found in registry");

         if Launch_Cap = Rose.Capabilities.Null_Capability then
            Error (Name & ": command not found");
            return;
         end if;

         Rose.Interfaces.Processes.Launch.Client.Open (Client, Launch_Cap);
         Read_Signature (Client, Current);

         if not Current.Valid then
            Error (Name & ": not a command");
         elsif (for some I in 2 .. Options_Last =>
                  Word_Text (I) = "--help")
         then
            Put_Help (Current);
         elsif (for some I in 2 .. Options_Last =>
                  Word_Text (I) = "--version")
         then
            Put_Version (Current);
         else
            Launch
              (Name, Current, Client, Line, Words, Count, Sudo, Output,
               Stage, Start_Before, Job, Place, Bound);

            --  The command commits its versions itself (ADR 0026), so
            --  they are released whether it completed, failed, or wasn't
            --  run, which drops what it didn't commit. Launch ends a
            --  redirection when the command ends; if it wasn't run, the
            --  redirection is ended here, and the file is as it was. A
            --  pipeline does all this when its last stage has ended
            --  (Run_Pipeline).

            if Stage = 0 then
               Petal.Session.End_Redirection (Completed => False);
               Petal.Session.Release_Versions;
               Petal.Removals.Discard_All;
               Petal.Session.Release_Files;
            end if;
         end if;

         Rose.Interfaces.Processes.Launch.Client.Close (Client);
      exception
         when E : Invocation_Error =>

            --  Each call to the command's launcher handles its own
            --  failure ("cannot launch"), so this is a call that petal
            --  made while it set the command up, which said nothing
            --  more particular (#2185).

            Error
              (Petal.Session.With_Reason
                 (Name & ": cannot run the command", E));
            Rose.Interfaces.Processes.Launch.Client.Close (Client);
      end;
   end Run_Command;

   ------------------
   -- Run_Pipeline --
   ------------------

   procedure Run_Pipeline
     (Line  : String;
      Words : Word_Array;
      Count : Natural;
      Job   : Job_Access := null)
   is
      use all type Petal.Command_Lines.Stages_Result;
      Result : Petal.Command_Lines.Stages_Result;
   begin
      Petal.Command_Lines.Find_Stages
        (Line, Words, Count, Stages, Stage_Count, Result);

      case Result is
         when Pipeline =>
            null;
         when No_Pipe =>
            Stage_Count := 0;
            return;
         when Missing_Command =>
            Error ("missing command next to |");
            Stage_Count := 0;
            return;
         when Too_Many_Stages =>
            Error ("a pipeline can have at most" & Max_Stages'Image
                   & " commands");
            Stage_Count := 0;
            return;
      end case;

      --  cd and pwd are petal's own, and change or write its current
      --  directory, not a stream. run runs petal's own lines (#1642).

      Has_Chosen := False;

      for Index in 1 .. Stage_Count loop
         declare
            First : constant String :=
              Lower (Line (Words (Stages (Index).First).First
                           .. Words (Stages (Index).First).Last));
         begin
            if First = "cd" or else First = "pwd" or else First = "run" then
               Error (First & " can't be part of a pipeline");
               Stage_Count := 0;
               return;
            elsif First = "columns" and then Index < Stage_Count then
               Error ("columns can only end a pipeline");
               Stage_Count := 0;
               return;
            end if;
         end;
      end loop;

      --  columns, the last word of a pipeline, is petal's own: it names
      --  the columns of the table that the command before it shows at
      --  the console, which petal's text adapter shows (#1403). It isn't a
      --  stage.

      declare
         Last  : Petal.Command_Lines.Stage_Range renames
           Stages (Stage_Count);
         First : constant String :=
           Lower (Line (Words (Last.First).First .. Words (Last.First).Last));
      begin
         if First = "columns" then
            if Last.Last /= Last.First + 1 then
               Error ("columns takes one word, the fields to show,"
                      & " separated by commas, as columns name,size");
               Stage_Count := 0;
               return;
            end if;

            declare
               Names : constant String :=
                 Line (Words (Last.Last).First .. Words (Last.Last).Last);
            begin
               if Names'Length > Max_Chosen_Columns then
                  Error ("columns: too many fields");
                  Stage_Count := 0;
                  return;
               end if;
               Chosen_Length := Names'Length;
               Chosen_Columns (1 .. Chosen_Length) := Names;
               Has_Chosen := True;
               Stage_Count := Stage_Count - 1;
            end;
         end if;
      end;

      --  The pipes go in a bank of their own, with the commands before
      --  the last.

      if Rose.System_Calls.Own_Bank.Cap = Rose.Capabilities.Null_Capability
      then
         Error ("petal has no bank for a pipeline");
         Stage_Count := 0;
         return;
      end if;

      if not Own_Bank_Open then
         Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
         Own_Bank_Open := True;
      end if;

      declare
         Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                 Own_Bank.Create_Sub_Bank (0, 0);
      begin
         if Sub.Bank_Cap = Rose.Capabilities.Null_Capability then
            Error ("petal has no bank for a pipeline");
            Stage_Count := 0;
            return;
         end if;
         Pipeline_Bank.Open (Sub.Bank_Cap);
         Have_Pipeline_Bank := True;
      end;

      Stage_Words := Words;
      Pipeline_Started := False;
      Pipeline_Aborted := False;
      Pipeline_Completed := True;

      Run_Stage (Line, 1, null, Job);

      --  A background pipeline that started is the job's now: its bank,
      --  and the readers of its pipes, which petal releases as the
      --  stages end. The runners have the writers (#1723).

      if Job /= null then
         if Pipeline_Started and then not Pipeline_Aborted then
            --  The clients are limited, so their caps move: the bank's
            --  interface cap, which is all that Pipeline_Bank has used,
            --  and each reader's Read and Release, which the stage after
            --  it loaded to get its input.

            Job.Bank.Open (Pipeline_Bank.Bank_Cap);
            Have_Pipeline_Bank := False;
            Job.Stage_Count := Stage_Count;
            for Index in 1 .. Stage_Count loop
               if Pipes (Index).Open then
                  Job.Pipes (Index) := Pipes (Index).Id;
                  Pipes (Index).Id := Petal.Pipes.No_Pipe;
               end if;
               if Pipes (Index).Open and then not Pipes (Index).Closed then
                  Job.Readers (Index).Open_Cap_Set
                    (Read    => Pipes (Index).Reader.Get_Read_Cap,
                     Release => Pipes (Index).Reader.Get_Release_Cap);
                  Rose.System_Calls.Delete_Cap
                    (Pipes (Index).Reader.Get_Interface_Cap);
                  Job.Reader_Open (Index) := True;
                  Pipes (Index).Closed := True;
               end if;
            end loop;
            Job.Started := True;
         else
            Forget_Stages (Job);
         end if;
      end if;

      --  Every stage has ended, or, in the background, has started. A
      --  redirection is committed only if they all completed (ADR 0055,
      --  section 4), and the versions and files that the stages were
      --  given are released, as for a command on its own.

      Petal.Session.End_Redirection
        (Completed =>
           Pipeline_Started
           and then Pipeline_Completed
           and then not Pipeline_Aborted);
      Petal.Session.Release_Versions;
      Petal.Removals.Discard_All;
      Petal.Session.Release_Files;

      --  Petal's own caps of the pipes, and the pipes, unless a job has
      --  taken them; the stages, and anything else in the bank, go with
      --  it.

      for Index in 1 .. Stage_Count loop
         if Pipes (Index).Open then
            if not Pipes (Index).Writer_Moved then
               Pipes (Index).Writer.Forget;
            end if;
            Pipes (Index).Writer_Moved := False;
            if not Pipes (Index).Closed then
               Pipes (Index).Reader.Forget;
            end if;
            if Pipes (Index).Adapter_Open then
               declare
                  Unused_Closed : Boolean;
               begin
                  Petal.Adapters.Finish
                    (Pipes (Index).Adapter, Unused_Closed);
               end;
               Pipes (Index).Adapter_Open := False;
            end if;
            if Pipes (Index).Id /= Petal.Pipes.No_Pipe then
               Petal.Pipes.Discard (Pipes (Index).Id);
               Pipes (Index).Id := Petal.Pipes.No_Pipe;
            end if;
            Pipes (Index).Adapted := False;
            Pipes (Index).Open := False;
         end if;
      end loop;

      if Have_Pipeline_Bank then
         begin
            Pipeline_Bank.Destroy;
         exception
            when Invocation_Error =>
               null;
         end;
         Pipeline_Bank.Close;
         Have_Pipeline_Bank := False;
      end if;

      Stage_Count := 0;
      Has_Chosen := False;
   end Run_Pipeline;

   ----------------
   -- Run_Prompt --
   ----------------

   procedure Run_Prompt
     (Interpreter : Rose.Capabilities.Capability;
      Interrupt   : Rose.Capabilities.Capability)
   is
      Endpoint : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
   begin
      if Terminal_Cap = Rose.Capabilities.Null_Capability then
         Error ("petal has no console for the interpreter");
         return;
      end if;

      declare
         Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Registry.Find ("prompt");
      begin
         Endpoint := Found.Launch_Command (Rose.System_Calls.Own_Bank.Cap);
      end;

      if Endpoint = Rose.Capabilities.Null_Capability then
         Error ("prompt can't be launched for the interpreter");
         return;
      end if;

      Rose.Core.Prompt_Client.Call
        (Endpoint              => Endpoint,
         Console               => Terminal_Cap,
         Handle_Signal         => Rose.System_Calls.Handle_Signal_Capability,
         Interpreter           => Interpreter,
         Interpreter_Interrupt => Interrupt);
      Rose.System_Calls.Delete_Cap (Endpoint);
      Reset_Console;
   exception
      when Invocation_Error =>
         if Endpoint /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Endpoint);
         end if;
         Reset_Console;
         Error ("prompt failed");
   end Run_Prompt;

   ---------------
   -- Run_Stage --
   ---------------

   procedure Run_Stage
     (Line         : String;
      Stage        : Positive;
      Start_Before : access procedure (Started : out Boolean);
      Job          : Job_Access)
   is
      First : constant Positive := Stages (Stage).First;
      Last  : constant Natural := Stages (Stage).Last;
      Words : Word_Array;

      function Word_Text (Index : Positive) return String
      is (Line (Stage_Words (Index).First .. Stage_Words (Index).Last));

   begin
      --  The prefixes sudo CATEGORIES, toolbar END WIDTH and with
      --  ROLE=COMMAND, as for a command on its own (Run). Launch refuses
      --  with in a pipeline.

      if Lower (Word_Text (First)) = "sudo"
        or else Lower (Word_Text (First)) = "toolbar"
        or else Lower (Word_Text (First)) = "with"
      then
         declare
            use all type Petal.Command_Lines.Prefix_Result;
            Prefixes : Petal.Command_Lines.Prefix_Set;
            Result   : Petal.Command_Lines.Prefix_Result;
         begin
            Petal.Command_Lines.Read_Prefixes
              (Line, Stage_Words, First, Last, Prefixes, Result);
            if Result /= Prefixes_Read then
               Report_Prefixes (Line, Stage_Words, Prefixes, Result);
               Pipeline_Completed := False;
               return;
            end if;

            for I in Prefixes.Command .. Last loop
               Words (I - Prefixes.Command + 1) := Stage_Words (I);
            end loop;
            Run_Command
              (Line, Words, Last - Prefixes.Command + 1,
               (if Prefixes.Has_Sudo
                then Line (Prefixes.Sudo.First .. Prefixes.Sudo.Last)
                else ""),
               Stage, Start_Before, Job, Place => Place_Of (Prefixes),
               Bound => Prefixes.Bindings);
         end;
      else
         for I in First .. Last loop
            Words (I - First + 1) := Stage_Words (I);
         end loop;
         Run_Command
           (Line, Words, Last - First + 1, "", Stage, Start_Before, Job);
      end if;
   end Run_Stage;

   -------------------
   -- Seconds_Image --
   -------------------

   function Seconds_Image (Nanoseconds : Rose.Words.Word_64) return String is
      use type Rose.Words.Word_64;
      Micro   : constant Rose.Words.Word_64 :=
        Nanoseconds / 1_000 mod 1_000_000;
      Seconds : constant String :=
        Rose.Words.Word_64'Image (Nanoseconds / 1_000_000_000);
      Digits_6 : constant String :=
        Rose.Words.Word_64'Image (1_000_000 + Micro);
   begin
      return Seconds (Seconds'First + 1 .. Seconds'Last) & "."
        & Digits_6 (Digits_6'First + 2 .. Digits_6'Last) & " s";
   end Seconds_Image;

   --------------------
   -- Set_Accounting --
   --------------------

   procedure Set_Accounting (Service : Rose.Capabilities.Capability) is
   begin
      Accounting_Cap := Service;
   end Set_Accounting;

   -------------------
   -- Set_Interrupt --
   -------------------

   procedure Set_Interrupt (Signal : Rose.Capabilities.Capability) is
   begin
      if Terminal_Cap /= Rose.Capabilities.Null_Capability then
         Console.Set_Interrupt (Signal);
      end if;
   exception
      when Invocation_Error =>
         Error ("cannot set the console's interrupt");
   end Set_Interrupt;

   ----------------
   -- Set_Random --
   ----------------

   procedure Set_Random (Random : Rose.Capabilities.Capability) is
   begin
      Random_Cap := Random;
   end Set_Random;

   ------------------
   -- Set_Registry --
   ------------------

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
      Rights   : Rose.Capabilities.Capability)
   is
   begin
      Commands_Cap := Commands;
      Rose.Interfaces.Commands.Lookup.Client.Open (Registry, Commands_Cap);
      Terminal_Cap := Terminal;
      if Terminal_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Screens.Terminal.Client.Open (Console, Terminal_Cap);
      end if;
      Clock_Cap := Clock;
      Timer_Cap := Timer;
      Hosts_Cap := Hosts;
      if Hosts_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Network.Remote_Hosts.Client.Open
           (Command_Launch.Hosts, Hosts_Cap);
      end if;
      Status_Cap := Status;
      Resolver_Cap := Resolver;
      if Resolver_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Network.Resolver.Client.Open
           (Command_Launch.Resolver, Resolver_Cap);
      end if;

      --  Petal's http scheme is made from its own Remote_Hosts and
      --  Resolver, so it reaches the hosts that petal's words reach, and
      --  no others (ADR 0057, section 3). Without a network, or if http
      --  refuses, petal has no http scheme, and refuses http words as it
      --  refuses any scheme it doesn't know.

      Http_Cap := Http;
      if Http_Cap /= Rose.Capabilities.Null_Capability
        and then Hosts_Cap /= Rose.Capabilities.Null_Capability
      then
         declare
            Web : Rose.Interfaces.Network.Http.Client.Http_Client :=
              Rose.Interfaces.Network.Http.Client.From_Cap (Http_Cap);
            Names : Rose.Interfaces.Network.Resolver.Client.Resolver_Client
              := Rose.Interfaces.Network.Resolver.Client.From_Cap
                (Resolver_Cap);
         begin
            declare
               Scheme : constant Rose.Interfaces.Files.Scheme
                 .Scheme_Object'Class :=
                   Web.Get_Scheme (Command_Launch.Hosts, Names);
            begin
               Petal.Session.Add_Scheme ("http", Scheme.Scheme_Cap);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end if;

      Stats_Cap := Stats;
      Observing_Cap := Observe;
      if Observing_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Processes.Observing.Client.Open
           (Observing, Observing_Cap);
      end if;
      Windows_Cap := Windows;
      if Windows_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Screens.Toolbar_Opener.Client.Open
           (Opener, Windows_Cap);
      end if;
      Rights_Cap := Rights;
      if Rights_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Users.Rights.Client.Open
           (Command_Launch.Rights, Rights_Cap);
      end if;
   end Set_Registry;

   --------------
   -- Set_Sink --
   --------------

   procedure Set_Sink (Sink : Rose.Capabilities.Capability) is
   begin
      Sink_Cap := Sink;
   end Set_Sink;

   -----------------------
   -- Set_User_Packages --
   -----------------------

   procedure Set_User_Packages (Layer : Rose.Capabilities.Capability) is
   begin
      User_Layer_Cap := Layer;
   end Set_User_Packages;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server
     (Name           : String;
      Interface_Name : String;
      H              : in out Held_Resources;
      Cap            : out Rose.Capabilities.Capability;
      Interrupt      : out Rose.Capabilities.Capability;
      Result         : out Server_Start)
   is
      Item        : Signature renames Server_Signature;
      Buffer      : Storage_Array renames Server_Buffer.Bytes;
      Client      : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Launch_Cap  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Params      : aliased Rose.Invocation.Invocation_Record;
      Data        : array
        (0 .. Rose.Invocation.Max_Parameter_Words - 1) of Rose.Words.Word :=
          (others => 0);
      Word_Count  : Natural := 0;
      Caps        : Rose.Capabilities.Capability_Array
        (1 .. Rose.Launch_Manifests.Max_Caps) :=
        (others => Rose.Capabilities.Null_Capability);
      Cap_Count   : Natural := 0;
      Buffer_Last : Storage_Count := 0;
      Fits        : Boolean := True;
      Names       : Rose.Launch_Manifests.Writer;
      Serving     : Natural := 0;
      Endpoint    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;

      procedure Add_Item (Text : String);
      --  Add Text to Buffer, as the next item, or clear Fits if there is
      --  no room for it.

      function Default_Word
        (Argument : Argument_Record)
         return Rose.Words.Word;
      --  The data word of Argument's default: a Boolean or a number.

      procedure Give
        (Index : Natural;
         Given : Rose.Capabilities.Capability);
      --  Send Given as cap Index of the launch call.

      --------------
      -- Add_Item --
      --------------

      procedure Add_Item (Text : String) is
         Length : constant Storage_Count := Text'Length;
         Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
         Rest   : Storage_Count := Length;
      begin
         if Buffer_Last + Size > Buffer'Last then
            Fits := False;
            return;
         end if;

         --  The length, little-endian.

         for I in Storage_Offset range 1 .. 4 loop
            Buffer (Buffer_Last + I) := Storage_Element (Rest mod 256);
            Rest := Rest / 256;
         end loop;
         for I in Text'Range loop
            Buffer (Buffer_Last + 5 + Storage_Offset (I - Text'First)) :=
              Character'Pos (Text (I));
         end loop;
         Buffer (Buffer_Last + 5 + Length .. Buffer_Last + Size) :=
           (others => 0);
         Buffer_Last := Buffer_Last + Size;
      end Add_Item;

      ------------------
      -- Default_Word --
      ------------------

      function Default_Word
        (Argument : Argument_Record)
         return Rose.Words.Word
      is
         Text   : constant String := Value (Item, Argument.Default);
         Number : Rose.Words.Word := 0;
      begin
         if Argument.Of_Type = Boolean_Type then
            return (if Lower (Text) = "true" then 1 else 0);
         end if;

         for Ch of Text loop
            exit when Ch not in '0' .. '9';
            Number := Number * 10 + Character'Pos (Ch) - 48;
         end loop;
         return Number;
      end Default_Word;

      ----------
      -- Give --
      ----------

      procedure Give
        (Index : Natural;
         Given : Rose.Capabilities.Capability)
      is
      begin
         Caps (Index + 1) := Given;
         Cap_Count := Natural'Max (Cap_Count, Index + 1);
      end Give;

   begin
      Cap := Rose.Capabilities.Null_Capability;
      Interrupt := Rose.Capabilities.Null_Capability;
      Result := Not_Found;

      --  The registry answers a name it doesn't have with the null cap.

      begin
         declare
            Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
              Registry.Find (Lower (Name));
         begin
            Launch_Cap := Found.Launch_Cap;
         end;
      exception
         when Invocation_Error =>
            Launch_Cap := Rose.Capabilities.Null_Capability;
      end;

      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Client, Launch_Cap);
      Read_Signature (Client, Item);
      if not Item.Valid then
         Result := Not_A_Command;
      else
         Serving := Result_Of (Item, Interface_Name);
         Result := (if Serving = 0 then Wrong_Result else Started);
      end if;

      --  Its arguments are their defaults, and a stream that isn't given
      --  is petal's own, as are the streams of its roles.

      for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
         exit when Result /= Started;
         case Argument.Place is
            when Word_Place =>
               if Argument.Has_Default then
                  Data (Argument.Index) := Default_Word (Argument);
                  Word_Count := Natural'Max (Word_Count, Argument.Index + 1);
               else
                  Result := Needs_Argument;
               end if;
            when List_Place =>
               Data (Argument.Count_Word) := 0;
               Word_Count :=
                 Natural'Max (Word_Count, Argument.Count_Word + 1);
            when Item_Place =>
               if not Argument.Has_Default then
                  Result := Needs_Argument;
               end if;
            when Cap_Place =>
               if Defaults_To_Standard_Input (Item, Argument) then
                  Give (Argument.Index, Rose.Standard_Streams.Standard_Input);
               elsif Is_Output_Stream (Item, Argument)
                 and then not Argument.As_Interface
               then
                  Give (Argument.Index,
                        Rose.Standard_Streams.Standard_Output);
               elsif Defaults_To_Null (Item, Argument) then
                  null;
               else
                  Result := Needs_Argument;
               end if;
         end case;
      end loop;

      for Stream of Item.Streams (1 .. Item.Stream_Count) loop
         Give (Stream.Cap_Index,
               (case Stream.Kind is
                   when Input_Stream  => Rose.Standard_Streams.Standard_Input,
                   when Output_Stream =>
                      Rose.Standard_Streams.Standard_Output,
                   when Error_Stream  =>
                      Rose.Standard_Streams.Standard_Error));
      end loop;

      --  Its other roles: those that petal has itself, and not those
      --  that it gets for each command, which the command it serves would
      --  be released with.

      for Role of Item.Role_Caps (1 .. Item.Role_Cap_Count) loop
         exit when Result /= Started;
         declare
            Given : Rose.Capabilities.Capability :=
              Rose.Capabilities.Null_Capability;
         begin
            case Role.Kind is
               when Create_Endpoint_Cap =>
                  Given := Rose.System_Calls.Create_Endpoint_Capability;
               when Rescind_Cap =>
                  Given := Rose.System_Calls.Rescind_Cap_Capability;
               when Create_Signal_Cap =>
                  Given := Rose.System_Calls.Create_Signal_Capability;
               when Handle_Signal_Cap =>
                  Given := Rose.System_Calls.Handle_Signal_Capability;
               when Delete_Cap | Screen_Service_Cap | Cap_Set_Service_Cap
                  | Replace_Process_Cap
               =>
                  null;
               when Find_Command_Cap =>
                  Given := Commands_Cap;
               when Clock_Service_Cap =>
                  Given := Clock_Cap;
               when Timer_Service_Cap =>
                  Given := Timer_Cap;
               when Remote_Hosts_Service_Cap =>
                  Given := Hosts_Cap;
               when Package_State_Cap =>
                  Given :=
                    Petal.Session.Package_State
                      (Value (Item, Item.Package_Name),
                       Petal.Session.Package_Major
                         (Value (Item, Item.Package_Name),
                          Value (Item, Item.Version)));
               when Package_Library_Cap =>
                  Given :=
                    Petal.Session.Package_Library
                      (Value (Item, Item.Package_Name),
                       Petal.Session.Package_Major
                         (Value (Item, Item.Package_Name),
                          Value (Item, Item.Version)));
               when Previous_Package_State_Cap =>
                  Given :=
                    Petal.Session.Previous_Package_State
                      (Value (Item, Item.Package_Name),
                       Petal.Session.Package_Major
                         (Value (Item, Item.Package_Name),
                          Value (Item, Item.Version)));
               when Library_Role_Cap =>
                  Given :=
                    Petal.Session.Package_Library
                      (Value (Item, Role.Library), Value (Item, Role.Major));
               when Console_Cap =>
                  Result := Needs_Console;
               when others =>
                  Result := Unsupported_Role;
            end case;

            if Result = Started
              and then Given = Rose.Capabilities.Null_Capability
              and then Role.Kind in Clock_Service_Cap | Timer_Service_Cap
                                  | Remote_Hosts_Service_Cap
                                  | Package_State_Cap | Package_Library_Cap
                                  | Previous_Package_State_Cap
                                  | Library_Role_Cap
            then
               Result := Missing_Role;
            end if;
            Give (Role.Cap_Index, Given);
         end;
      end loop;

      --  The manifest, then the strings, in order of their item numbers.

      if Result = Started then
         Rose.Launch_Manifests.Clear (Names);
         Write_Manifest (Item, Cap_Count, Word_Count, Names);
         Rose.Launch_Manifests.Put_Item (Names, Buffer, Buffer_Last);
         if Rose.Launch_Manifests.Overflowed (Names)
           or else Buffer_Last = 0
         then
            Result := Not_Started;
         end if;
      end if;

      if Result = Started then
         for Item_Number in 1 .. Item.Argument_Count loop
            for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
               if Argument.Place = Item_Place
                 and then Argument.Index = Item_Number
               then
                  Add_Item (Value (Item, Argument.Default));
               end if;
            end loop;
         end loop;
         if not Fits then
            Result := Not_Started;
         end if;
      end if;

      if Result = Started then
         declare
            Bank_Cap : constant Rose.Capabilities.Capability :=
              New_Server_Bank (H);
         begin
            if Bank_Cap = Rose.Capabilities.Null_Capability then
               Result := No_Bank;
            else
               Client.Launch_Command_With_Interrupt
                 (Bank      => Bank_Cap,
                  Endpoint  => Endpoint,
                  Interrupt => Interrupt);
               H.Server_Interrupts (H.Server_Count) := Interrupt;
               if Endpoint = Rose.Capabilities.Null_Capability then
                  Result := Not_Started;
               end if;
            end if;
         end;
      end if;

      --  The call completes with the cap, and the command goes on to
      --  serve it.

      if Result = Started then
         Rose.System_Calls.Initialize_Send (Params, Endpoint);
         for I in 0 .. Word_Count - 1 loop
            Rose.System_Calls.Send_Word (Params, Data (I));
         end loop;
         Rose.System_Calls.Send_Caps (Params, Caps (1 .. Cap_Count));
         Rose.System_Calls.Send_Buffer
           (Params, Buffer'Length, Buffer'Address, True);
         Rose.System_Calls.Receive_Words (Params, 2);
         Rose.System_Calls.Receive_Caps
           (Params, Item.Results (Serving).Cap_Index + 1);
         Rose.System_Calls.Invoke_Capability (Params);
         Rose.System_Calls.Delete_Cap (Endpoint);

         if Params.Control.Flags (Rose.Invocation.Error) then
            Result := Not_Started;
         elsif Params.Control.Flags (Rose.Invocation.Send_Words)
           and then Params.Data (0) /= 0
         then
            if Natural (Params.Control.Last_Sent_Word) >= 1
              and then Params.Data (1) /= 0
            then
               declare
                  Length  : constant Natural :=
                    Natural'Min (Natural (Params.Data (1)), Buffer'Length);
                  Message : String (1 .. Length)
                    with Import, Address => Buffer'Address;
               begin
                  Error (Name & ": " & Message);
               end;
            end if;
            Result := Not_Started;
         else
            Cap :=
              Rose.Invocation.Sent_Cap
                (Params,
                 Rose.Invocation.Capability_Index
                   (Item.Results (Serving).Cap_Index));
            if Cap = Rose.Capabilities.Null_Capability then
               Result := No_Result;
            else
               H.Server_Caps (H.Server_Count) := Cap;
            end if;
         end if;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Close (Client);
   exception
      when Invocation_Error =>
         Cap := Rose.Capabilities.Null_Capability;
         Result := Not_Started;
   end Start_Server;

   -------------------
   -- Wait_For_Jobs --
   -------------------

   procedure Wait_For_Jobs (Name : String) is

      function Done return Boolean
      is (if Name = "" then Jobs.Is_Empty else Find_Job (Name) = null);

   begin
      if Name /= "" and then Find_Job (Name) = null then
         Error ("wait: there is no job " & Name);
         return;
      end if;

      --  The runners keep the jobs' ends, and the server task serves
      --  petal's calls meanwhile (#1969).

      loop
         Collect_Jobs;
         exit when Done;
         Petal.Serving.Wait;
      end loop;
   end Wait_For_Jobs;

   ----------
   -- Warn --
   ----------

   procedure Warn (Message : String) is
   begin
      Ada_Text_IO.Put_Line ("petal: warning: " & Message);
   end Warn;

begin
   Petal.Runners.Set_Report_Handler (Report_End'Access);
end Petal.Command_Launch;
