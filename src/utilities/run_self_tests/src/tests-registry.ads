with Rose.Capabilities;
with Rose.Objects;

with Rose.Interfaces.Commands.Lookup;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Network.Http.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Replacement;
with Rose.Interfaces.Processes.Replacer.Client;
with Rose.Interfaces.Archives.Zip_Archive;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Time.Timer.Client;

package Tests.Registry is

   --  A client loads a cap for each operation it calls, and keeps it
   --  until it is closed. Run_Self_Tests' cap table is not large enough
   --  for every test to make its own clients of the same interfaces, so
   --  the registry makes one of each, and the tests share it (#1451).
   --  A test must not close a shared client.

   procedure Set_Commands
     (Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class);
   --  Find programs through Commands, the command registry's Commands
   --  interface, which Run_Self_Tests is given for its Find_Command role
   --  (#460).

   procedure Set_Clock (Clock : Rose.Capabilities.Capability);
   --  The clock's Clock interface, which Run_Self_Tests is given for its
   --  Clock_Service role (ADR 0020).

   function Clock return Rose.Capabilities.Capability;
   --  The clock's Clock interface.

   procedure Set_Bank (Bank : Rose.Capabilities.Capability);
   --  The Bank that Run_Self_Tests is given for its Storage_Service role,
   --  or the null cap if it has none, as when petal runs it.

   function Bank return Rose.Capabilities.Capability;
   --  The bank, or the null cap.

   procedure Set_Bank_Cap_Sets (Cap_Sets : Rose.Capabilities.Capability);
   --  The same cap set server's Bank_Constructor (#849), or the null
   --  cap.

   function Bank_Cap_Sets return Rose.Capabilities.Capability;
   --  The cap set server's Bank_Constructor, or the null cap.

   procedure Set_Screen (Screen : Rose.Capabilities.Capability);
   --  The screen driver's Surface, which Run_Self_Tests is given for its
   --  Screen_Service role when there is a framebuffer (#582), or the null
   --  cap.

   function Screen return Rose.Capabilities.Capability;
   --  The screen's surface, or the null cap.

   procedure Set_Cap_Sets (Cap_Sets : Rose.Capabilities.Capability);
   --  The userland cap set server's Constructor, which Run_Self_Tests is
   --  given for its Cap_Set_Service role (#825), or the null cap.

   function Cap_Sets return Rose.Capabilities.Capability;
   --  The cap set server's Constructor, or the null cap.

   procedure Set_Replacer (Replacer : Rose.Capabilities.Capability);
   --  Mem's Replacer, which Run_Self_Tests is given for its
   --  Replace_Process role on a fresh install (#866), or the null cap.

   function Replacer return Rose.Capabilities.Capability;
   --  Mem's Replacer, or the null cap.

   procedure Set_Timer (Timer : Rose.Capabilities.Capability);
   --  The timer server's Timer interface, which Run_Self_Tests is given
   --  for its Timer_Service role on a fresh install (#1014), or the null
   --  cap.

   function Timer return Rose.Capabilities.Capability;
   --  The timer's Timer interface, or the null cap.

   procedure Set_Remote_Hosts (Hosts : Rose.Capabilities.Capability);
   --  net's Remote_Hosts, which Run_Self_Tests is given for its
   --  Remote_Hosts_Service role on a fresh install (#297), or the null
   --  cap.

   function Remote_Hosts return Rose.Capabilities.Capability;

   procedure Set_Network_Status (Status : Rose.Capabilities.Capability);
   --  net's Status, for the Status_Service role (#297), or the null cap.

   function Network_Status return Rose.Capabilities.Capability;

   procedure Set_Resolver (Resolver : Rose.Capabilities.Capability);
   --  dns's Resolver, for the Resolver_Service role (#300), or the null
   --  cap.

   function Resolver return Rose.Capabilities.Capability;

   procedure Set_Http (Http : Rose.Capabilities.Capability);
   --  http's Network.HTTP, for the HTTP_Service role (#1382), or the null
   --  cap.

   function Http return Rose.Capabilities.Capability;

   procedure Set_Leander_Library
     (Library : Rose.Capabilities.Capability);
   --  The Directory of //library/language/leander, for the library role
   --  Language.Leander_Library (ADR 0062, ADR 0065), or the null cap.

   function Leander_Library return Rose.Capabilities.Capability;

   procedure Set_Tests_Library
     (Library : Rose.Capabilities.Capability);
   --  The Directory of //library/rose/core/tests, for the library role
   --  Core.Tests_Library (ADR 0062), or the null cap. The contract test
   --  reads its archive there (ADR 0074; #1932).

   function Tests_Library return Rose.Capabilities.Capability;

   procedure Set_User_Layers (Layers : Rose.Capabilities.Capability);
   --  The packages server's User_Layers, which init gives, for the user
   --  layers test (#2083), or the null cap.

   function User_Layers return Rose.Capabilities.Capability;

   type Bank_Reference is
     not null access all Rose.Interfaces.Storage.Bank.Client.Bank_Client;

   function Own_Bank_Client return Bank_Reference;
   --  The shared client of Run_Self_Tests' own bank.

   function Bank_Client return Bank_Reference;
   --  The shared client of Bank, the Storage_Service bank.

   function Remote_Hosts_Client
     return not null access Rose.Interfaces.Network.Remote_Hosts.Client
       .Remote_Hosts_Client;

   function Network_Status_Client
     return not null access Rose.Interfaces.Network.Status.Client
       .Status_Client;

   function Resolver_Client
     return not null access Rose.Interfaces.Network.Resolver.Client
       .Resolver_Client;

   function Http_Client
     return not null access Rose.Interfaces.Network.Http.Client
       .Http_Client;

   function Timer_Client
     return not null access Rose.Interfaces.Time.Timer.Client.Timer_Client;

   function Replacer_Client
     return not null access Rose.Interfaces.Processes.Replacer.Client
       .Replacer_Client;
   --  The shared clients of Remote_Hosts, Network_Status, Resolver, Http,
   --  Timer and Replacer.

   function Start_Replacement
     (Control : Rose.Capabilities.Capability)
      return Rose.Interfaces.Processes.Replacement.Replacement_Object'Class;
   --  The Replacer's Replace_Process (Control). Mem refuses it with
   --  Request_Would_Block until a checkpoint has made room for the
   --  handover (#2122), so this waits on the timer and asks again, as
   --  Rose.Limits.Replacement_Room_Waits says (#2263). Raises
   --  Rose.Interfaces.Objects.Invocation_Error if it still fails.

   function Commands return Rose.Capabilities.Capability;
   --  The command registry's Commands interface, which Run_Self_Tests is
   --  given for its Find_Command role.

   function Create_Endpoint return Rose.Capabilities.Capability;
   --  The create endpoint cap that Run_Self_Tests is given for its
   --  Create_Endpoint role.

   type Launcher_Reference is
     not null access all Rose.Interfaces.Processes.Launch.Launch_Object'Class;

   function Has_Command (Name : String) return Boolean;
   --  True if the command registry has the program Name. A text-only
   --  install leaves the display's programs out (#1941), and the tests
   --  that need them are skipped.

   function Launcher (Name : String) return Launcher_Reference;
   --  The shared client of the Launch interface of the program Name. The
   --  registry asks the command registry for it the first time, and
   --  keeps it.

   function Launcher_Cap
     (Name : String)
      return Rose.Capabilities.Capability;
   --  The cap of the Launch interface of the program Name.

   function Launch
     (Name : String)
      return Rose.Capabilities.Capability;
   --  Launch the program Name, and return the interface that it
   --  publishes, or the null cap if the launch failed.

   --  A directory is a command, Rose.Core.Directory (#831).

   function Directory_Endpoint
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability;
   --  Launch the directory command against Bank, or Run_Self_Tests' own
   --  bank if it is null, and return its command endpoint, or the null
   --  cap if the launch failed.

   procedure Start_Directory
     (Endpoint : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Previous : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kinds    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability);
   --  Make the launch call of the directory command whose endpoint is
   --  Endpoint, with the file and directory launch caps, the cap set
   --  server and the table of kinds Kinds, taking over from Previous if it
   --  is a cap, and return its Writable_Directory and its Replaceable
   --  interface. Raises Invocation_Error if the call fails.

   function Launch_Directory
     (Bank  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kinds : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability;
   --  Launch a new directory against Bank, as Directory_Endpoint does,
   --  with the table of kinds Kinds, and return its Writable_Directory,
   --  or the null cap if the launch failed.

   Test_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Files.Writable_File.Writable_File_Interface;
   --  The kind of file that Test_Kinds has (ADR 0047, section 1). The
   --  file command serves it, so a file of it is an ordinary file in all
   --  but its kind, and its id is an interface's, Writable_File's, which
   --  is neither of the ids of an ordinary file.

   Records_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Records.Sequence.Sequence_Interface;
   --  The kind of a record file (ADR 0047, section 5), which the records
   --  command serves.

   Zip_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface;
   --  The kind of a zip archive (ADR 0074), which the zip command serves.

   function Test_Kinds
     (Bank    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Viewing : Boolean := False)
      return Rose.Capabilities.Capability;
   --  Launch the kinds command against Bank, or Run_Self_Tests' own bank
   --  if it is null, add Test_Kind to it, served by the file command,
   --  Records_Kind, served by the records command, and Zip_Kind, served by
   --  the zip command, with the zip_view command as its viewer (ADR 0074,
   --  section 9), and return its Kind_Table, or its Viewing_Kind_Table if
   --  Viewing, or the null cap if any of it failed.

   --  The file server is a command, Rose.Core.File (#867).

   function File_Endpoint
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability;
   --  Launch the file command against Bank, or Run_Self_Tests' own bank if
   --  it is null, and return its command endpoint, or the null cap if the
   --  launch failed.

   procedure Start_File
     (Endpoint : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Previous : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability);
   --  Make the launch call of the file command whose endpoint is Endpoint,
   --  taking over from Previous if it is a cap, and return its file and
   --  its Replaceable interface. Raises Invocation_Error if the call
   --  fails.

   function Launch_File
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability;
   --  Launch a new file against Bank, as File_Endpoint does, and return
   --  its Writable_File, or the null cap if the launch failed.

   function Launch_Null_Directory return Rose.Capabilities.Capability;
   --  Launch the null stream command as Launch_Null_Stream does, and
   --  return its null directory (ADR 0040, section 5), or the null cap.

   function Launch_Null_Stream return Rose.Capabilities.Capability;
   --  Launch the null stream command, Rose.Core.Null_Stream (ADR 0035),
   --  against Run_Self_Tests' own bank, and return its Stream, or the
   --  null cap if the launch failed.

end Tests.Registry;
