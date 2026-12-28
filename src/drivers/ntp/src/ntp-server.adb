with Ada.Exceptions;
with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Paths;
with Rose.Random;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Network.Datagram.Client;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Time.Clock_Sync.Client;
with Rose.Interfaces.Time.Time_Servers_Admin.Server;
with Rose.Interfaces.Time.Timer.Client;

with NTP.Packets;
with NTP.Polling;
with NTP.Server_Lists;

package body NTP.Server is

   use type Rose.Words.Word_32;
   use type NTP.Polling.Moment;

   package Admin_Server renames Rose.Interfaces.Time.Time_Servers_Admin.Server;
   package Datagram_Client renames Rose.Interfaces.Network.Datagram.Client;
   package Restorable_Server renames
     Rose.Interfaces.Processes.Restorable.Server;
   package Settings_Client renames
     Rose.Interfaces.Files.Writable_Directory.Client;

   Datagram_Signal_Bit : constant := 8;
   Timer_Signal_Bit    : constant := 9;

   Tick : constant NTP.Polling.Moment := 10_000_000;
   --  The kernel's tick, near enough: a timer is set a tick late, so that
   --  it never fires before what it is for is due.

   Default_Server_1 : aliased constant String := "0.pool.ntp.org";
   Default_Server_2 : aliased constant String := "1.pool.ntp.org";
   Default_Server_3 : aliased constant String := "2.pool.ntp.org";
   Default_Server_4 : aliased constant String := "3.pool.ntp.org";

   type Name_Access is access constant String;

   Built_In_Servers : constant array (1 .. 4) of Name_Access :=
                        (Default_Server_1'Access, Default_Server_2'Access,
                         Default_Server_3'Access, Default_Server_4'Access);
   --  The defaults if the library has no list that ntp can read. The
   --  install copies the same names to //library/rose/core/ntp-servers
   --  (#1884).

   List_Name : constant String := "ntp-servers";
   --  The default list's file in the library's rose/core directory, and
   --  the administrator's in its settings (#1885), which replaces it.

   Settings_Name : constant String := "ntp-settings";
   --  Rose.Paths's name for the settings directory, so that Set_Servers
   --  writes the list with Ada.Text_IO, which commits it when it closes
   --  the file, as zones writes the system's zone.

   --  The root object takes the restore notice.

   type Client_Object is limited
     new Restorable_Server.Restorable_Interface with null record;

   overriding function Restorable_Cap
     (Item : in out Client_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Client_Object);
   --  The clock may be held at the checkpoint's time: start a round at
   --  the next timer signal.

   --  The administrator's interface (#1885), which init gives the rights
   --  broker, which gives it out under sudo time.

   type Admin_Object is limited
     new Admin_Server.Time_Servers_Admin_Interface with null record;

   overriding function Time_Servers_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Set_Servers
     (Item : in out Admin_Object;
      List : String);

   overriding function Servers
     (Item : in out Admin_Object)
      return String;

   Max_Address_Length : constant := 64;

   type Endpoint_Record is
      record
         Open           : Boolean := False;
         Datagram       : Datagram_Client.Datagram_Client;
         Nonce          : Timestamp := 0;
         Sent           : Real_Time := 0;
         Address        : String (1 .. Max_Address_Length);
         Address_Length : Natural := 0;
         Port           : NTP.Server_Lists.Port_Number :=
                            NTP.Server_Lists.NTP_Port;
      end record;
   --  The endpoint of a slot of the round in progress, the request's
   --  nonce and the local time it was sent, and the server's address and
   --  port.

   Context    : aliased Rose.Server.Server_Context;
   The_Client : aliased Client_Object;
   The_Admin  : aliased Admin_Object;
   Poller     : NTP.Polling.Poller;
   Hosts      : Rose.Interfaces.Network.Remote_Hosts.Client
                  .Remote_Hosts_Client;
   Status     : Rose.Interfaces.Network.Status.Client.Status_Client;
   Resolver   : Rose.Interfaces.Network.Resolver.Client.Resolver_Client;
   Clock      : Rose.Interfaces.Time.Clock_Sync.Client.Clock_Sync_Client;
   Timer      : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Library : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  The library's rose/core directory, read-only, or null.

   Settings     : Settings_Client.Writable_Directory_Client;
   Has_Settings : Boolean := False;
   --  The library's rose/core/settings, writable, which Rose.Paths names
   --  //ntp-settings, if init gave it.

   Defaults        : NTP.Polling.Name_Array (1 .. NTP.Polling.Max_Servers);
   Default_Count   : Natural := 0;
   Defaults_Loaded : Boolean := False;
   --  The servers asked after the network's, always (ADR 0072, section
   --  5): the settings' list if there is one, and otherwise the library's.
   --  They are read when ntp starts, after a restore, so that a list
   --  changed since is used, and when Set_Servers writes the settings.

   Endpoints : array (NTP.Polling.Slot_Index) of Endpoint_Record;

   Datagram_Signal : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
   Timer_Signal    : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;

   Invoke_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  Server names, and addresses, go through the invoke buffer. ntp has
   --  no standard streams, which would have given it one.

   Timer_Due : NTP.Polling.Moment := NTP.Polling.Moment'Last;
   --  When the earliest timer that is set will expire, or Moment'Last if
   --  none is set. A timer that is no longer needed is left to expire.

   Started : Boolean := False;
   --  The poller has been started, here or in the version that this one
   --  took over from.

   Restore_Pending : Boolean := False;
   --  A restore notice has come, and the poller hasn't been told.

   Format : constant Rose.Words.Word_32 := 3;
   --  The version of this server's part of the state (#1094):
   --
   --    the restore notice's identifier
   --    whether the poller has started, and a restore notice is waiting
   --    the poller
   --    the Time.Time_Servers_Admin object's identifier (from format 2,
   --    #1885)
   --
   --  Read_State reads formats 1 and 2 too: format 1 has no
   --  Time.Time_Servers_Admin, and both hold the poller without where its
   --  next round starts (format 3, #2342).

   Taken_Over    : Boolean := False;
   Restorable_Id : Rose.Objects.Capability_Identifier := 0;
   Admin_Id      : Rose.Objects.Capability_Identifier := 0;
   Has_Admin_Id  : Boolean := False;

   Last_Seen : NTP.Polling.Moment := 0;
   --  The latest monotonic time read, for when the clock can't be read.

   procedure Close_Endpoints;
   --  Release the endpoints of the round in progress, if any.

   procedure Correct (Offset : Nanoseconds);
   --  Ask the clock to add Offset, and tell the poller if it refuses.

   function Find_Host
     (Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  The host Name: an address from ntp's Remote_Hosts, or a name from
   --  the resolver.

   procedure Finish_Round;
   --  End the round in progress, release its endpoints, and correct the
   --  clock if the servers agree.

   procedure Gather_Servers
     (Names        : out NTP.Polling.Name_Array;
      Count        : out Natural;
      Network_Read : out Boolean)
     with Pre => Names'Length >= NTP.Polling.Max_Servers + Defaults'Length;
   --  The network's time servers, and then the defaults, in the first
   --  Count elements of Names. If net couldn't be asked, Network_Read is
   --  False, and they are only the defaults.

   function Is_Address (Name : String) return Boolean;
   --  Name is an IPv4 address in dotted form, rather than a name to
   --  resolve.

   function Is_Refusal (Message : String) return Boolean;
   --  Message, of the Invocation_Error from Correct_Realtime, carries a
   --  reason: the clock answered by raising, which is how it refuses a
   --  correction (Time.Clock_Sync). A call that didn't reach the clock,
   --  as while it is replaced, fails with the operation's name alone.

   procedure Load_Defaults;
   --  Read the default servers from the settings' list, or if there is
   --  none, from the library's. If neither has a list that can be read,
   --  they are the built-in ones; a list with no servers has none, and
   --  ntp asks only the network's servers.

   function Monotonic return NTP.Polling.Moment;

   function New_Nonce return Timestamp;
   --  64 random bits, not all zero (ADR 0072, section 8).

   procedure On_Datagram_Signal;
   --  Replies have arrived: give each to the poller, and finish the round
   --  if every slot has answered.

   procedure On_Timer_Signal;
   --  A timer has expired: start or finish a round if one is due.

   procedure Open_Slot
     (Slot : NTP.Polling.Slot_Index;
      Name : String);
   --  Find the server Name, as a list gives it, open an endpoint to its
   --  port, and send it a request. If that fails, or its address and
   --  port are another slot's, the slot is abandoned.

   procedure Read_List
     (Directory : in out
        Rose.Interfaces.Files.Directory.Directory_Object'Class;
      Found     : out Boolean);
   --  Read the list in Directory into the defaults, if it has one, which
   --  Found says. Raises if the list can't be read.

   procedure Refresh_Servers;
   --  Give the poller the network's time servers, and the defaults. If
   --  net can't be asked, the poller keeps the servers it has, unless it
   --  has none.

   procedure Reschedule;
   --  Set a timer for the poller's next event, unless one is set for
   --  that time or earlier.

   procedure Start_Again;
   --  Take up the servers' list again, and start as after a restore, at
   --  a timer's signal.

   procedure Start_Round;
   --  Ask the servers that the poller chooses.

   procedure Step;
   --  Start the poller, or take the restore notice, if either is waiting,
   --  and then finish or start a round if one is due.

   ---------------------
   -- Close_Endpoints --
   ---------------------

   procedure Close_Endpoints is
   begin
      for Endpoint of Endpoints loop
         if Endpoint.Open then
            begin
               Datagram_Client.Close (Endpoint.Datagram);
            exception
               when others =>
                  null;
            end;
            Endpoint.Open := False;
         end if;
         Endpoint.Address_Length := 0;
      end loop;
   end Close_Endpoints;

   -------------
   -- Correct --
   -------------

   procedure Correct (Offset : Nanoseconds) is
   begin
      Clock.Correct_Realtime (Rose.Interfaces.Core.Units.Duration (Offset));
   exception
      when E : Rose.Interfaces.Objects.Invocation_Error =>
         if Is_Refusal (Ada.Exceptions.Exception_Message (E)) then

            --  The clock refused it (ADR 0072, section 4): an
            --  administrator has to decide.

            NTP.Polling.Refused (Poller, Monotonic, Offset);
         else

            --  The clock couldn't be reached, as during an update: ask
            --  again soon.

            NTP.Polling.Retry (Poller, Last_Seen);
         end if;
      when others =>
         NTP.Polling.Retry (Poller, Last_Seen);
   end Correct;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Hosts_Cap       : Rose.Capabilities.Capability;
      Status_Cap      : Rose.Capabilities.Capability;
      Resolver_Cap    : Rose.Capabilities.Capability;
      Clock_Sync_Cap  : Rose.Capabilities.Capability;
      Library_Cap     : Rose.Capabilities.Capability;
      Settings_Cap    : Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Last);

      --  ntp.driver's caps are in the slots it gives them, which an
      --  update keeps (#1094). The rest are the command's roles, which
      --  init gives it (#1884), and the handover passes on (#901).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Create_Signal_Cap);

      Library := Library_Cap;
      if Settings_Cap /= Rose.Capabilities.Null_Capability then
         Settings_Client.Open (Settings, Settings_Cap);
         Rose.Paths.Add_Name (Settings_Name, Settings);
         Has_Settings := True;
      end if;

      Rose.Interfaces.Network.Remote_Hosts.Client.Open (Hosts, Hosts_Cap);
      Rose.Interfaces.Network.Status.Client.Open (Status, Status_Cap);
      Rose.Interfaces.Network.Resolver.Client.Open (Resolver, Resolver_Cap);
      Rose.Interfaces.Time.Clock_Sync.Client.Open (Clock, Clock_Sync_Cap);
      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);

      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);
      Datagram_Signal :=
        Rose.System_Calls.Create_Signal_Cap (Datagram_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Signal_Bit, On_Timer_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Datagram_Signal_Bit, On_Datagram_Signal'Access);

      if Taken_Over then
         Restorable_Server.Attach
           (Context, The_Client'Access, Restorable_Id);
      else
         Restorable_Server.Attach (Context, The_Client'Access);
      end if;
      if Has_Admin_Id then
         Admin_Server.Attach (Context, The_Admin'Access, Admin_Id);
      else
         Admin_Server.Attach (Context, The_Admin'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      --  The first round, or the schedule that a new version took over,
      --  goes on at a timer's signal, so that the launch doesn't wait for
      --  the clock.

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (1, Timer_Signal);
      begin
         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;

      Admin := The_Admin.Time_Servers_Admin_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ---------------
   -- Find_Host --
   ---------------

   function Find_Host
     (Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
   begin
      if Is_Address (Name) then
         return Hosts.Get_Host (Name);
      else
         return Resolver.Resolve (Name);
      end if;
   end Find_Host;

   ------------------
   -- Finish_Round --
   ------------------

   procedure Finish_Round is
      Now     : constant NTP.Polling.Moment := Monotonic;
      Agreed  : Boolean;
      Offset  : Nanoseconds;
   begin
      NTP.Polling.Finish_Round
        (Poller, Now, Clock.Realtime_Is_Trusted, Agreed, Offset);
      Close_Endpoints;
      if Agreed then
         Correct (Offset);
      end if;
   end Finish_Round;

   --------------------
   -- Gather_Servers --
   --------------------

   procedure Gather_Servers
     (Names        : out NTP.Polling.Name_Array;
      Count        : out Natural;
      Network_Read : out Boolean)
   is
   begin
      Count := 0;
      Network_Read := True;
      begin
         for I in 1 .. Status.Time_Server_Count loop
            exit when Count = NTP.Polling.Max_Servers;
            declare
               Name : constant String := Status.Time_Server (I);
            begin
               if Name'Length in 1 .. NTP.Polling.Max_Name_Length then
                  Count := Count + 1;
                  Names (Names'First + Count - 1) :=
                    NTP.Polling.To_Name (Name);
               end if;
            end;
         end loop;
      exception
         when others =>

            --  net may be between restores, or being replaced.

            Count := 0;
            Network_Read := False;
      end;

      for Name of Defaults (1 .. Default_Count) loop
         Count := Count + 1;
         Names (Names'First + Count - 1) := Name;
      end loop;
   end Gather_Servers;

   ----------------
   -- Is_Address --
   ----------------

   function Is_Address (Name : String) return Boolean is
   begin
      return Name'Length > 0
        and then (for all Ch of Name => Ch in '0' .. '9' | '.');
   end Is_Address;

   ----------------
   -- Is_Refusal --
   ----------------

   function Is_Refusal (Message : String) return Boolean is
   begin

      --  The message is "Operation: reason" (Rose.System_Calls.Reasons),
      --  and an operation's name has no colon.

      for I in Message'First .. Message'Last - 1 loop
         if Message (I) = ':' and then Message (I + 1) = ' ' then
            return True;
         end if;
      end loop;
      return False;
   end Is_Refusal;

   -------------------
   -- Load_Defaults --
   -------------------

   procedure Load_Defaults is
      use type Rose.Capabilities.Capability;
      Found : Boolean := False;

      procedure Use_Built_In;

      ------------------
      -- Use_Built_In --
      ------------------

      procedure Use_Built_In is
      begin
         Default_Count := 0;
         for Name of Built_In_Servers loop
            Default_Count := Default_Count + 1;
            Defaults (Default_Count) := NTP.Polling.To_Name (Name.all);
         end loop;
      end Use_Built_In;

   begin
      Defaults_Loaded := True;

      if Has_Settings then
         begin
            Read_List (Settings, Found);
         exception
            when others =>
               Found := False;
         end;
         if Found then
            return;
         end if;
      end if;

      if Library = Rose.Capabilities.Null_Capability then
         Use_Built_In;
         return;
      end if;

      declare
         Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      begin
         Rose.Interfaces.Files.Directory.Client.Open (Directory, Library);
         Read_List (Directory, Found);
      end;
      if not Found then
         Use_Built_In;
      end if;
   exception
      when others =>
         Use_Built_In;
   end Load_Defaults;

   ---------------
   -- Monotonic --
   ---------------

   function Monotonic return NTP.Polling.Moment is
   begin
      Last_Seen := NTP.Polling.Moment (Clock.Monotonic);
      return Last_Seen;
   end Monotonic;

   ---------------
   -- New_Nonce --
   ---------------

   function New_Nonce return Timestamp is
      Bytes : System.Storage_Elements.Storage_Array (1 .. 8);
      Value : Timestamp := 0;
   begin
      while Value = 0 loop
         Rose.Random.Fill (Bytes);
         for Byte of Bytes loop
            Value := Value * 256 + Timestamp (Byte);
         end loop;
      end loop;
      return Value;
   end New_Nonce;

   ------------------------
   -- On_Datagram_Signal --
   ------------------------

   procedure On_Datagram_Signal is
      use type Index;
   begin
      if not NTP.Polling.In_Round (Poller) then
         return;
      end if;

      for Slot in 1 .. NTP.Polling.Slots (Poller) loop
         if Endpoints (Slot).Open then
            declare
               Buffer : Octets (1 .. 2 * NTP.Packets.Packet_Size);
               Last   : Index;
            begin
               loop
                  begin
                     Endpoints (Slot).Datagram.Receive (Buffer, Last);
                  exception
                     when others =>

                        --  The server's port was unreachable, which net
                        --  reports once.

                        Last := 0;
                  end;
                  exit when Last < Buffer'First;

                  NTP.Polling.Take_Reply
                    (Poller, Slot,
                     NTP.Packets.Parse
                       (Data     => Buffer (Buffer'First .. Last),
                        Nonce    => Endpoints (Slot).Nonce,
                        Sent     => Endpoints (Slot).Sent,
                        Received => Real_Time (Clock.Realtime)));
               end loop;
            end;
         end if;
      end loop;

      if NTP.Polling.All_Answered (Poller) then
         Finish_Round;
      end if;
      Reschedule;
   end On_Datagram_Signal;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
   begin
      Timer_Due := NTP.Polling.Moment'Last;
      Step;
   end On_Timer_Signal;

   ---------------
   -- Open_Slot --
   ---------------

   procedure Open_Slot
     (Slot : NTP.Polling.Slot_Index;
      Name : String)
   is
      Endpoint : Endpoint_Record renames Endpoints (Slot);
   begin
      if not NTP.Server_Lists.Is_Server (Name) then
         NTP.Polling.Abandon (Poller, Slot);
         return;
      end if;

      declare
         Port : constant NTP.Server_Lists.Port_Number :=
                  NTP.Server_Lists.Port (Name);
         Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Find_Host (NTP.Server_Lists.Host (Name));
      begin
         declare
            Address : constant String := Host.Address;
         begin

         --  Two names, such as two of the Pool's, can give one server,
         --  whose answers would agree with each other. Two ports of one
         --  address are two servers only when a list names them so.

            if Address'Length > Max_Address_Length
              or else (for some Other in 1 .. Slot - 1 =>
                         Endpoints (Other).Address
                           (1 .. Endpoints (Other).Address_Length)
                         = Address
                         and then Endpoints (Other).Port = Port)
            then
               Rose.System_Calls.Delete_Cap (Host.Host_Cap);
               NTP.Polling.Abandon (Poller, Slot);
               return;
            end if;

            Endpoint.Address (1 .. Address'Length) := Address;
            Endpoint.Address_Length := Address'Length;
            Endpoint.Port := Port;

            declare
               Service : Rose.Interfaces.Network.Service
                 .Service_Object'Class :=
                   Host.Get_Service (Port);
            begin
               declare
                  Opened : Rose.Interfaces.Network.Datagram
                    .Datagram_Object'Class := Service.Open_Datagram;
               begin
                  Datagram_Client.Open
                    (Endpoint.Datagram, Opened.Datagram_Cap);
                  Endpoint.Open := True;
               end;
               Rose.System_Calls.Delete_Cap (Service.Service_Cap);
            exception
               when others =>
                  Rose.System_Calls.Delete_Cap (Service.Service_Cap);
                  raise;
            end;
            Rose.System_Calls.Delete_Cap (Host.Host_Cap);
         end;
      exception
         when others =>
            Rose.System_Calls.Delete_Cap (Host.Host_Cap);
            raise;
      end;

      Endpoint.Datagram.Notify (Datagram_Signal);

      declare
         Request : Octets (1 .. NTP.Packets.Packet_Size);
      begin
         Endpoint.Nonce := New_Nonce;
         NTP.Packets.Put_Request (Request, Endpoint.Nonce);
         Endpoint.Sent := Real_Time (Clock.Realtime);
         Endpoint.Datagram.Send (Request);
      end;

   exception
      when others =>

         --  No address, outside ntp's set of hosts, or net has too many
         --  endpoints: this round goes without the server.

         if Endpoint.Open then
            begin
               Datagram_Client.Close (Endpoint.Datagram);
            exception
               when others =>
                  null;
            end;
            Endpoint.Open := False;
         end if;
         NTP.Polling.Abandon (Poller, Slot);
   end Open_Slot;

   ---------------
   -- Read_List --
   ---------------

   procedure Read_List
     (Directory : in out
        Rose.Interfaces.Files.Directory.Directory_Object'Class;
      Found     : out Boolean)
   is
      use type Ada.Streams.Stream_Element_Offset;
      package Reader_Client renames
        Rose.Interfaces.Streams.Releasable_Reader.Client;

      Index : constant Natural := Directory.Find_Entry (List_Name);
   begin
      Found := Index /= 0;
      if not Found then
         return;
      end if;

      declare
         File   : Rose.Interfaces.Files.File.File_Object'Class :=
           Directory.Get_Ordinary_File (Index);
         Length : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset (File.Size);
         Size   : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset'Min
             (NTP.Server_Lists.Max_Size, Length);
         Bytes  : Ada.Streams.Stream_Element_Array (1 .. Size);
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := File.Open_Reader;
         Next   : Ada.Streams.Stream_Element_Offset := 1;
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         Rose.Interfaces.Files.File.Client.Close
           (Rose.Interfaces.Files.File.Client.File_Client (File));
         while Next <= Size loop
            Reader.Read (Bytes (Next .. Size), Last);
            exit when Last < Next;
            Next := Last + 1;
         end loop;
         Reader_Client.Close (Reader_Client.Releasable_Reader_Client (Reader));

         declare
            Text : String (1 .. Natural (Next - 1));
         begin
            for I in Text'Range loop
               Text (I) := Character'Val
                 (Bytes (Ada.Streams.Stream_Element_Offset (I)));
            end loop;
            if Length > Size then

               --  The list was cut: leave out a last name that may have
               --  been cut short.

               NTP.Server_Lists.Parse
                 (NTP.Server_Lists.Whole_Lines (Text),
                  Defaults, Default_Count);
            else
               NTP.Server_Lists.Parse (Text, Defaults, Default_Count);
            end if;
         end;
      end;
   end Read_List;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "ntp: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Boolean'Read (Stream, Started);
      Boolean'Read (Stream, Restore_Pending);
      if Version >= 3 then
         NTP.Polling.Poller'Read (Stream, Poller);
      else
         NTP.Polling.Read_Without_Start (Stream, Poller);
      end if;
      if Version >= 2 then
         Rose.Objects.Capability_Identifier'Read (Stream, Admin_Id);
         Has_Admin_Id := True;
      end if;

      Taken_Over := True;
   end Read_State;

   ---------------------
   -- Refresh_Servers --
   ---------------------

   procedure Refresh_Servers is
      Names        : NTP.Polling.Name_Array
                       (1 .. NTP.Polling.Max_Servers + Defaults'Length);
      Count        : Natural;
      Network_Read : Boolean;
   begin
      Gather_Servers (Names, Count, Network_Read);

      --  Without the network's servers, the poller would forget their
      --  state, such as a DENY that dropped one, and ask them afresh when
      --  net answers again.

      if Network_Read or else NTP.Polling.Count (Poller) = 0 then
         NTP.Polling.Set_Servers (Poller, Names (1 .. Count));
      end if;
   end Refresh_Servers;

   ----------------
   -- Reschedule --
   ----------------

   procedure Reschedule is
      Event : constant NTP.Polling.Moment := NTP.Polling.Next_Event (Poller);
   begin
      if Event >= Timer_Due then
         return;
      end if;

      declare
         Now          : constant NTP.Polling.Moment := Monotonic;
         Wait         : constant NTP.Polling.Moment :=
                          (if Event > Now then Event - Now else 0) + Tick;
         Milliseconds : constant NTP.Polling.Moment :=
                          NTP.Polling.Moment'Min (Wait / 1_000_000,
                                                  2 ** 31);
         Handle       : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (Rose.Words.Word (Milliseconds), Timer_Signal);
      begin

         --  The handle would only cancel the timer, and ntp lets its
         --  timers expire.

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         Timer_Due := Event;
      end;
   end Reschedule;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Client_Object)
      return Rose.Capabilities.Capability
   is (Restorable_Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Client_Object) is
      pragma Unreferenced (Item);
   begin

      --  The timers set before the checkpoint were not saved. The clock
      --  and dns take their own notices, so ntp asks neither now, and
      --  starts the round at a timer's signal.

      Timer_Due := NTP.Polling.Moment'Last;
      Start_Again;
   end Restored;

   -------------
   -- Servers --
   -------------

   overriding function Servers
     (Item : in out Admin_Object)
      return String
   is
      pragma Unreferenced (Item);
      Names           : NTP.Polling.Name_Array
                          (1 .. NTP.Polling.Max_Servers + Defaults'Length);
      Count           : Natural;
      Ignored_Network : Boolean;

      function Lines (First : Positive) return String
      is (if First > Count then ""
          else NTP.Polling.Image (Names (First)) & ASCII.LF
               & Lines (First + 1));

   begin
      if not Defaults_Loaded then
         Load_Defaults;
      end if;
      Gather_Servers (Names, Count, Ignored_Network);
      return Lines (1);
   end Servers;

   -----------------
   -- Set_Servers --
   -----------------

   overriding procedure Set_Servers
     (Item : in out Admin_Object;
      List : String)
   is
      pragma Unreferenced (Item);

      --  List is the request's buffer, so copy it before ntp calls the
      --  settings' directory.

      Text : constant String (1 .. List'Length) := List;
   begin
      if not Has_Settings then
         raise Constraint_Error with "ntp: the settings can't be written";
      elsif Text'Length > NTP.Server_Lists.Max_Size then
         raise Constraint_Error with "ntp: the list is too long";
      elsif NTP.Server_Lists.First_Bad_Line (Text) /= 0 then
         raise Constraint_Error
           with "ntp: line"
           & Natural'Image (NTP.Server_Lists.First_Bad_Line (Text))
           & " of the list isn't a server";
      end if;

      if Text'Length = 0 then
         begin
            Settings_Client.Delete_File (Settings, List_Name);
         exception
            when others =>

               --  There was no setting.

               null;
         end;
      else

         --  The list is written as a new version, which Close commits
         --  (ADR 0026).

         declare
            File : Ada.Text_IO.File_Type;
         begin
            Ada.Text_IO.Create
              (File, Ada.Text_IO.Out_File,
               "//" & Settings_Name & "/" & List_Name);
            Ada.Text_IO.Put (File, Text);
            if Text (Text'Last) /= ASCII.LF then
               Ada.Text_IO.New_Line (File);
            end if;
            Ada.Text_IO.Close (File);
         end;
      end if;

      Start_Again;
   end Set_Servers;

   -----------------
   -- Start_Again --
   -----------------

   procedure Start_Again is
   begin
      Restore_Pending := True;
      Defaults_Loaded := False;

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (1, Timer_Signal);
      begin
         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;
   end Start_Again;

   -----------------
   -- Start_Round --
   -----------------

   procedure Start_Round is
      Servers : NTP.Polling.Slot_Servers;
      Slots   : NTP.Polling.Slot_Count;
   begin
      Refresh_Servers;
      NTP.Polling.Start_Round
        (Poller, Monotonic, Clock.Realtime_Is_Trusted, Servers, Slots);

      for Slot in 1 .. Slots loop
         Open_Slot
           (Slot,
            NTP.Polling.Image (NTP.Polling.Server (Poller, Servers (Slot))));
      end loop;
   end Start_Round;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------
   -- Step --
   ----------

   procedure Step is
   begin
      if not Defaults_Loaded then
         Load_Defaults;
      end if;

      if not Started then
         NTP.Polling.Start (Poller, Monotonic);
         Started := True;
      end if;

      if Restore_Pending then
         Close_Endpoints;
         NTP.Polling.Restored (Poller, Monotonic);
         Restore_Pending := False;
      end if;

      if NTP.Polling.In_Round (Poller)
        and then (Monotonic >= NTP.Polling.Next_Event (Poller)
                  or else NTP.Polling.All_Answered (Poller))
      then
         Finish_Round;
      end if;

      if not NTP.Polling.In_Round (Poller)
        and then Monotonic >= NTP.Polling.Next_Event (Poller)
      then
         Start_Round;

         --  Every slot may have been abandoned already.

         if NTP.Polling.In_Round (Poller)
           and then NTP.Polling.All_Answered (Poller)
         then
            Finish_Round;
         end if;
      end if;

      Reschedule;

   exception
      when others =>

         --  The clock or net may be gone for a moment, as during an
         --  update: end the round, if there is one, as one that failed,
         --  and try again at the next timer.

         Close_Endpoints;
         NTP.Polling.Retry (Poller, Last_Seen);
         declare
            Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
              Timer.Set_Timer
                (Rose.Words.Word (NTP.Polling.First_Interval / Millisecond),
                 Timer_Signal);
         begin
            Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         end;
   end Step;

   ----------------------------
   -- Time_Servers_Admin_Cap --
   ----------------------------

   overriding function Time_Servers_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability
   is (Admin_Server.Cap_Of (Context, Item));

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
   begin
      Close_Endpoints;

      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Restorable_Server.Identifier_Of (Context, The_Client'Access));
      Boolean'Write (Stream, Started);
      Boolean'Write (Stream, Restore_Pending);
      NTP.Polling.Poller'Write (Stream, Poller);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Admin_Server.Identifier_Of (Context, The_Admin'Access));
   end Write_State;

end NTP.Server;
