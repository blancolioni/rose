
with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Reasons;
with Rose.System_Calls;
with Rose.Timer_Waits;

with Rose.Core.Directory_Client;
with Rose.Core.Kinds_Client;
with Rose.Core.File_Client;
with Rose.Core.Null_Stream_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Viewing_Kind_Registry.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Processes.Replacement.Client;

package body Tests.Registry is

   procedure Start_Null_Stream
     (Served   : out Rose.Capabilities.Capability;
      Null_Dir : out Rose.Capabilities.Capability);
   --  Launch the null stream command, against Run_Self_Tests' own bank,
   --  and return its Stream and its null directory, or null caps if the
   --  launch failed.

   Registry : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   Clock_Interface_Cap : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Bank_Interface_Cap  : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Screen_Surface_Cap  : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Cap_Sets_Cap        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Timer_Interface_Cap : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Bank_Cap_Sets_Cap   : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Replacer_Cap        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Remote_Hosts_Cap    : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Network_Status_Cap  : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Resolver_Cap        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Http_Cap            : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Leander_Library_Cap : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Tests_Library_Cap   : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   User_Layers_Cap     : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;

   Shared_Bank     : aliased Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Shared_Own_Bank : aliased Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Own_Bank_Open   : Boolean := False;
   Shared_Hosts    : aliased Rose.Interfaces.Network.Remote_Hosts.Client
     .Remote_Hosts_Client;
   Shared_Status   : aliased Rose.Interfaces.Network.Status.Client
     .Status_Client;
   Shared_Resolver : aliased Rose.Interfaces.Network.Resolver.Client
     .Resolver_Client;
   Shared_Http     : aliased Rose.Interfaces.Network.Http.Client.Http_Client;
   Shared_Timer    : aliased Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Shared_Replacer : aliased Rose.Interfaces.Processes.Replacer.Client
     .Replacer_Client;

   Max_Launchers   : constant := 32;
   Max_Name_Length : constant := 32;

   type Launcher_Name is
      record
         Name   : String (1 .. Max_Name_Length);
         Length : Natural := 0;
      end record;

   Launcher_Names : array (1 .. Max_Launchers) of Launcher_Name;
   Launchers      : array (1 .. Max_Launchers) of aliased
     Rose.Interfaces.Processes.Launch.Client.Launch_Client;
   Launcher_Count : Natural := 0;

   ----------
   -- Bank --
   ----------

   function Bank return Rose.Capabilities.Capability is
   begin
      return Bank_Interface_Cap;
   end Bank;

   -------------------
   -- Bank_Cap_Sets --
   -------------------

   function Bank_Cap_Sets return Rose.Capabilities.Capability is
   begin
      return Bank_Cap_Sets_Cap;
   end Bank_Cap_Sets;

   -----------------
   -- Bank_Client --
   -----------------

   function Bank_Client return Bank_Reference is
   begin
      return Shared_Bank'Access;
   end Bank_Client;

   --------------
   -- Cap_Sets --
   --------------

   function Cap_Sets return Rose.Capabilities.Capability is
   begin
      return Cap_Sets_Cap;
   end Cap_Sets;

   -----------
   -- Clock --
   -----------

   function Clock return Rose.Capabilities.Capability is
   begin
      return Clock_Interface_Cap;
   end Clock;

   --------------
   -- Commands --
   --------------

   function Commands return Rose.Capabilities.Capability is
   begin
      return Registry.Get_Interface_Cap;
   end Commands;

   ---------------------
   -- Create_Endpoint --
   ---------------------

   function Create_Endpoint return Rose.Capabilities.Capability is
   begin
      return Rose.System_Calls.Create_Endpoint_Capability;
   end Create_Endpoint;

   ------------------------
   -- Directory_Endpoint --
   ------------------------

   function Directory_Endpoint
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("directory").all;
   begin
      return Program.Launch_Command
        ((if Bank = Rose.Capabilities.Null_Capability
          then Rose.System_Calls.Own_Bank.Cap
          else Bank));
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Directory_Endpoint;

   -------------------
   -- File_Endpoint --
   -------------------

   function File_Endpoint
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("file").all;
   begin
      return Program.Launch_Command
        ((if Bank = Rose.Capabilities.Null_Capability
          then Rose.System_Calls.Own_Bank.Cap
          else Bank));
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end File_Endpoint;

   -----------------
   -- Has_Command --
   -----------------

   function Has_Command (Name : String) return Boolean is
   begin
      return Registry.Name_At (Registry.First_Position (Name)) = Name;
   end Has_Command;

   ----------
   -- Http --
   ----------

   function Http return Rose.Capabilities.Capability is
   begin
      return Http_Cap;
   end Http;

   -----------------
   -- Http_Client --
   -----------------

   function Http_Client
     return not null access Rose.Interfaces.Network.Http.Client
       .Http_Client
   is
   begin
      return Shared_Http'Access;
   end Http_Client;

   ------------
   -- Launch --
   ------------

   function Launch
     (Name : String)
      return Rose.Capabilities.Capability
   is
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher (Name).all;
      Process : Rose.Interfaces.Processes.Process_Control
        .Process_Control_Object'Class :=
        Program.Launch (Rose.System_Calls.Own_Bank.Cap);
      use type Rose.Capabilities.Capability;
   begin

      --  Elf answers a launch that fails with the null cap, for example
      --  when the kernel's process table is full (#724).

      if Process.Process_Control_Cap = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Process.Published_Interface;
   end Launch;

   ----------------------
   -- Launch_Directory --
   ----------------------

   function Launch_Directory
     (Bank  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kinds : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Endpoint : constant Rose.Capabilities.Capability :=
        Directory_Endpoint (Bank);
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;
      Start_Directory (Endpoint, Served, Control, Kinds => Kinds);
      return Served;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Launch_Directory;

   -----------------
   -- Launch_File --
   -----------------

   function Launch_File
     (Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Endpoint : constant Rose.Capabilities.Capability :=
        File_Endpoint (Bank);
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;
      Start_File (Endpoint, Served, Control);
      return Served;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Launch_File;

   ---------------------------
   -- Launch_Null_Directory --
   ---------------------------

   function Launch_Null_Directory return Rose.Capabilities.Capability is
      Served   : Rose.Capabilities.Capability;
      Null_Dir : Rose.Capabilities.Capability;
   begin
      Start_Null_Stream (Served, Null_Dir);
      Rose.System_Calls.Delete_Cap (Served);
      return Null_Dir;
   end Launch_Null_Directory;

   ------------------------
   -- Launch_Null_Stream --
   ------------------------

   function Launch_Null_Stream return Rose.Capabilities.Capability is
      Served   : Rose.Capabilities.Capability;
      Null_Dir : Rose.Capabilities.Capability;
   begin
      Start_Null_Stream (Served, Null_Dir);
      Rose.System_Calls.Delete_Cap (Null_Dir);
      return Served;
   end Launch_Null_Stream;

   --------------
   -- Launcher --
   --------------

   function Launcher (Name : String) return Launcher_Reference is
   begin
      for Index in 1 .. Launcher_Count loop
         if Launcher_Names (Index).Name (1 .. Launcher_Names (Index).Length)
           = Name
         then
            return Launchers (Index)'Access;
         end if;
      end loop;

      if Launcher_Count = Max_Launchers
        or else Name'Length > Max_Name_Length
      then
         raise Constraint_Error with
           "run_self_tests: no room to keep the launcher of " & Name;
      end if;

      declare
         Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Registry.Find (Name);
      begin
         Launcher_Count := Launcher_Count + 1;
         Launcher_Names (Launcher_Count).Name (1 .. Name'Length) := Name;
         Launcher_Names (Launcher_Count).Length := Name'Length;
         Launchers (Launcher_Count).Open (Found.Launch_Cap);
      end;

      return Launchers (Launcher_Count)'Access;
   end Launcher;

   ------------------
   -- Launcher_Cap --
   ------------------

   function Launcher_Cap
     (Name : String)
      return Rose.Capabilities.Capability
   is
   begin
      return Launcher (Name).Launch_Cap;
   end Launcher_Cap;

   ---------------------
   -- Leander_Library --
   ---------------------

   function Leander_Library return Rose.Capabilities.Capability is
   begin
      return Leander_Library_Cap;
   end Leander_Library;

   --------------------
   -- Network_Status --
   --------------------

   function Network_Status return Rose.Capabilities.Capability is
   begin
      return Network_Status_Cap;
   end Network_Status;

   ---------------------------
   -- Network_Status_Client --
   ---------------------------

   function Network_Status_Client
     return not null access Rose.Interfaces.Network.Status.Client
       .Status_Client
   is
   begin
      return Shared_Status'Access;
   end Network_Status_Client;

   ---------------------
   -- Own_Bank_Client --
   ---------------------

   function Own_Bank_Client return Bank_Reference is
   begin
      if not Own_Bank_Open then
         Shared_Own_Bank.Open (Rose.System_Calls.Own_Bank.Cap);
         Own_Bank_Open := True;
      end if;
      return Shared_Own_Bank'Access;
   end Own_Bank_Client;

   ------------------
   -- Remote_Hosts --
   ------------------

   function Remote_Hosts return Rose.Capabilities.Capability is
   begin
      return Remote_Hosts_Cap;
   end Remote_Hosts;

   -------------------------
   -- Remote_Hosts_Client --
   -------------------------

   function Remote_Hosts_Client
     return not null access Rose.Interfaces.Network.Remote_Hosts.Client
       .Remote_Hosts_Client
   is
   begin
      return Shared_Hosts'Access;
   end Remote_Hosts_Client;

   --------------
   -- Replacer --
   --------------

   function Replacer return Rose.Capabilities.Capability is
   begin
      return Replacer_Cap;
   end Replacer;

   ---------------------
   -- Replacer_Client --
   ---------------------

   function Replacer_Client
     return not null access Rose.Interfaces.Processes.Replacer.Client
       .Replacer_Client
   is
   begin
      return Shared_Replacer'Access;
   end Replacer_Client;

   --------------
   -- Resolver --
   --------------

   function Resolver return Rose.Capabilities.Capability is
   begin
      return Resolver_Cap;
   end Resolver;

   ---------------------
   -- Resolver_Client --
   ---------------------

   function Resolver_Client
     return not null access Rose.Interfaces.Network.Resolver.Client
       .Resolver_Client
   is
   begin
      return Shared_Resolver'Access;
   end Resolver_Client;

   ------------
   -- Screen --
   ------------

   function Screen return Rose.Capabilities.Capability is
   begin
      return Screen_Surface_Cap;
   end Screen;

   --------------
   -- Set_Bank --
   --------------

   procedure Set_Bank (Bank : Rose.Capabilities.Capability) is
   begin
      Bank_Interface_Cap := Bank;
      Shared_Bank.Open (Bank);
   end Set_Bank;

   -----------------------
   -- Set_Bank_Cap_Sets --
   -----------------------

   procedure Set_Bank_Cap_Sets (Cap_Sets : Rose.Capabilities.Capability)
   is
   begin
      Bank_Cap_Sets_Cap := Cap_Sets;
   end Set_Bank_Cap_Sets;

   ------------------
   -- Set_Cap_Sets --
   ------------------

   procedure Set_Cap_Sets (Cap_Sets : Rose.Capabilities.Capability) is
   begin
      Cap_Sets_Cap := Cap_Sets;
   end Set_Cap_Sets;

   ---------------
   -- Set_Clock --
   ---------------

   procedure Set_Clock (Clock : Rose.Capabilities.Capability) is
   begin
      Clock_Interface_Cap := Clock;
   end Set_Clock;

   ------------------
   -- Set_Commands --
   ------------------

   procedure Set_Commands
     (Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class)
   is
   begin
      Registry.Open (Commands.Lookup_Cap);
   end Set_Commands;

   --------------
   -- Set_Http --
   --------------

   procedure Set_Http (Http : Rose.Capabilities.Capability) is
   begin
      Http_Cap := Http;
      Shared_Http.Open (Http);
   end Set_Http;

   -------------------------
   -- Set_Leander_Library --
   -------------------------

   procedure Set_Leander_Library
     (Library : Rose.Capabilities.Capability)
   is
   begin
      Leander_Library_Cap := Library;
   end Set_Leander_Library;

   ------------------------
   -- Set_Network_Status --
   ------------------------

   procedure Set_Network_Status (Status : Rose.Capabilities.Capability) is
   begin
      Network_Status_Cap := Status;
      Shared_Status.Open (Status);
   end Set_Network_Status;

   ----------------------
   -- Set_Remote_Hosts --
   ----------------------

   procedure Set_Remote_Hosts (Hosts : Rose.Capabilities.Capability) is
   begin
      Remote_Hosts_Cap := Hosts;
      Shared_Hosts.Open (Hosts);
   end Set_Remote_Hosts;

   ------------------
   -- Set_Replacer --
   ------------------

   procedure Set_Replacer (Replacer : Rose.Capabilities.Capability) is
   begin
      Replacer_Cap := Replacer;
      Shared_Replacer.Open (Replacer);
   end Set_Replacer;

   ------------------
   -- Set_Resolver --
   ------------------

   procedure Set_Resolver (Resolver : Rose.Capabilities.Capability) is
   begin
      Resolver_Cap := Resolver;
      Shared_Resolver.Open (Resolver);
   end Set_Resolver;

   ----------------
   -- Set_Screen --
   ----------------

   procedure Set_Screen (Screen : Rose.Capabilities.Capability) is
   begin
      Screen_Surface_Cap := Screen;
   end Set_Screen;

   -----------------------
   -- Set_Tests_Library --
   -----------------------

   procedure Set_Tests_Library
     (Library : Rose.Capabilities.Capability)
   is
   begin
      Tests_Library_Cap := Library;
   end Set_Tests_Library;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer (Timer : Rose.Capabilities.Capability) is
   begin
      Timer_Interface_Cap := Timer;
      Shared_Timer.Open (Timer);
   end Set_Timer;

   ---------------------
   -- Set_User_Layers --
   ---------------------

   procedure Set_User_Layers (Layers : Rose.Capabilities.Capability) is
   begin
      User_Layers_Cap := Layers;
   end Set_User_Layers;

   ---------------------
   -- Start_Directory --
   ---------------------

   procedure Start_Directory
     (Endpoint : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Previous : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kinds    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      use type Rose.Capabilities.Capability;
      Fresh : constant Boolean :=
        Previous = Rose.Capabilities.Null_Capability;

      function Given
        (Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability
      is (if Fresh then Cap else Rose.Capabilities.Null_Capability);
      --  A new version takes its caps from the old one (#901).

      Linking : Rose.Capabilities.Capability;
      --  The directory's Linking_Directory, which no test links into.

   begin
      Rose.Core.Directory_Client.Call
        (Endpoint         => Endpoint,
         Create_Endpoint  => Given (Create_Endpoint),
         Cap_Set_Service  => Given (Cap_Sets_Cap),
         Clock_Service    => Given (Clock),
         File_Launch      =>
           (if Fresh then Launcher_Cap ("file")
            else Rose.Capabilities.Null_Capability),
         Directory_Launch =>
           (if Fresh then Launcher_Cap ("directory")
            else Rose.Capabilities.Null_Capability),
         Kinds            => Given (Kinds),
         Served           => Served,
         Control          => Control,
         Linking          => Linking,
         Previous         => Previous);
      Rose.System_Calls.Delete_Cap (Linking);
   end Start_Directory;

   ----------------
   -- Start_File --
   ----------------

   procedure Start_File
     (Endpoint : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Previous : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      use type Rose.Capabilities.Capability;
      Fresh : constant Boolean :=
        Previous = Rose.Capabilities.Null_Capability;

      function Given
        (Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability
      is (if Fresh then Cap else Rose.Capabilities.Null_Capability);
      --  A new version takes its caps from the old one (#901), so a
      --  handover passes Previous alone.

   begin
      Rose.Core.File_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Given (Create_Endpoint),
         Cap_Set_Service => Given (Cap_Sets_Cap),
         Clock_Service   => Given (Clock),
         Served          => Served,
         Control         => Control,
         Previous        => Previous);
   end Start_File;

   -----------------------
   -- Start_Null_Stream --
   -----------------------

   procedure Start_Null_Stream
     (Served   : out Rose.Capabilities.Capability;
      Null_Dir : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Program  : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("null_stream").all;
      Endpoint : constant Rose.Capabilities.Capability :=
        Program.Launch_Command (Rose.System_Calls.Own_Bank.Cap);
      Control  : Rose.Capabilities.Capability;
   begin
      Served := Rose.Capabilities.Null_Capability;
      Null_Dir := Rose.Capabilities.Null_Capability;
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its Replaceable interface, Control, isn't used here (#1094).

      Rose.Core.Null_Stream_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Create_Endpoint,
         Cap_Set_Service => Cap_Sets_Cap,
         Clock_Service   => Clock,
         Served          => Served,
         Null_Directory  => Null_Dir,
         Control         => Control);
      if Control /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Control);
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Served := Rose.Capabilities.Null_Capability;
         Null_Dir := Rose.Capabilities.Null_Capability;
   end Start_Null_Stream;

   -----------------------
   -- Start_Replacement --
   -----------------------

   function Start_Replacement
     (Control : Rose.Capabilities.Capability)
      return Rose.Interfaces.Processes.Replacement.Replacement_Object'Class
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Invocation.Invocation_Error;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      for Attempt in 1 .. Rose.Limits.Replacement_Room_Waits loop
         Rose.System_Calls.Initialize_Send
           (Params, Shared_Replacer.Get_Replace_Process_Cap);
         Rose.System_Calls.Send_Cap (Params, Control);
         Rose.System_Calls.Receive_Caps (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);

         if not Params.Control.Flags (Rose.Invocation.Error) then
            return Rose.Interfaces.Processes.Replacement.Client.From_Cap
              (Rose.Invocation.Sent_Cap (Params, 0));
         end if;

         exit when Params.Control.Error
           /= Rose.Invocation.Request_Would_Block
           or else Timer_Interface_Cap = Rose.Capabilities.Null_Capability
           or else Attempt = Rose.Limits.Replacement_Room_Waits;

         Rose.Timer_Waits.Wait
           (Shared_Timer, Rose.Limits.Replacement_Room_Wait_Milliseconds);
      end loop;

      raise Rose.Interfaces.Objects.Invocation_Error
        with Rose.System_Calls.Reasons.Failure_Message
          ("Processes.Replacer.Replace_Process", Params);
   end Start_Replacement;

   ----------------
   -- Test_Kinds --
   ----------------

   function Test_Kinds
     (Bank    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Viewing : Boolean := False)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Program  : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("kinds").all;
      Endpoint : constant Rose.Capabilities.Capability :=
        Program.Launch_Command
          ((if Bank = Rose.Capabilities.Null_Capability
            then Rose.System_Calls.Own_Bank.Cap
            else Bank));
      Registry : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
      Table    : Rose.Interfaces.Files.Viewing_Kind_Registry.Client
        .Viewing_Kind_Registry_Client;
      File     : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("file").all;
      Records  : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("records").all;
      Zip      : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("zip").all;
      Zip_View : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Launcher ("zip_view").all;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;
      Rose.Core.Kinds_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Create_Endpoint,
         Cap_Set_Service => Cap_Sets,
         Registry        => Registry,
         Control         => Control);
      Rose.System_Calls.Delete_Cap (Control);
      Table.Open (Registry);
      Table.Add_Kind (Test_Kind, File);
      Table.Add_Kind (Records_Kind, Records);
      Table.Add_Kind (Zip_Kind, Zip);
      Table.Add_Viewer (Zip_Kind, Zip_View);
      return (if Viewing then Table.Viewing_Kind_Table_Cap
              else Table.Kind_Table_Cap);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Test_Kinds;

   -------------------
   -- Tests_Library --
   -------------------

   function Tests_Library return Rose.Capabilities.Capability is
   begin
      return Tests_Library_Cap;
   end Tests_Library;

   -----------
   -- Timer --
   -----------

   function Timer return Rose.Capabilities.Capability is
   begin
      return Timer_Interface_Cap;
   end Timer;

   ------------------
   -- Timer_Client --
   ------------------

   function Timer_Client
     return not null access Rose.Interfaces.Time.Timer.Client.Timer_Client
   is
   begin
      return Shared_Timer'Access;
   end Timer_Client;

   -----------------
   -- User_Layers --
   -----------------

   function User_Layers return Rose.Capabilities.Capability is
   begin
      return User_Layers_Cap;
   end User_Layers;

end Tests.Registry;
