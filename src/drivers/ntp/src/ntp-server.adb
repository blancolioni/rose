with System.Storage_Elements;

with Rose.Objects;
with Rose.Random;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Network.Datagram.Client;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Time.Clock_Sync.Client;
with Rose.Interfaces.Time.Timer.Client;

with NTP.Packets;
with NTP.Polling;
with NTP.Server_Lists;

package body NTP.Server is

   use type Rose.Words.Word_32;
   use type NTP.Polling.Moment;

   package Datagram_Client renames Rose.Interfaces.Network.Datagram.Client;
   package Restorable_Server renames
     Rose.Interfaces.Processes.Restorable.Server;

   Datagram_Signal_Bit : constant := 8;
   Timer_Signal_Bit    : constant := 9;

   NTP_Port : constant := 123;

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
   --  install copies the same names to //library/rose-core/ntp-servers
   --  (#1884).

   List_Name : constant String := "ntp-servers";
   --  The default list's file in the library's rose-core directory.

   --  The root object takes the restore notice.

   type Client_Object is limited
     new Restorable_Server.Restorable_Interface with null record;

   overriding function Restorable_Cap
     (Item : in out Client_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Client_Object);
   --  The clock may be held at the checkpoint's time: start a round at
   --  the next timer signal.

   Max_Address_Length : constant := 64;

   type Endpoint_Record is
      record
         Open           : Boolean := False;
         Datagram       : Datagram_Client.Datagram_Client;
         Nonce          : Timestamp := 0;
         Sent           : Real_Time := 0;
         Address        : String (1 .. Max_Address_Length);
         Address_Length : Natural := 0;
      end record;
   --  The endpoint of a slot of the round in progress, the request's
   --  nonce and the local time it was sent, and the server's address.

   Context    : aliased Rose.Server.Server_Context;
   The_Client : aliased Client_Object;
   Poller     : NTP.Polling.Poller;
   Hosts      : Rose.Interfaces.Network.Remote_Hosts.Client
                  .Remote_Hosts_Client;
   Status     : Rose.Interfaces.Network.Status.Client.Status_Client;
   Resolver   : Rose.Interfaces.Network.Resolver.Client.Resolver_Client;
   Clock      : Rose.Interfaces.Time.Clock_Sync.Client.Clock_Sync_Client;
   Timer      : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Library : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  The library's rose-core directory, read-only, or null.

   Defaults        : NTP.Polling.Name_Array (1 .. NTP.Polling.Max_Servers);
   Default_Count   : Natural := 0;
   Defaults_Loaded : Boolean := False;
   --  The default servers, asked after the network's, always (ADR 0072,
   --  section 5). They are read from the library when ntp starts, and
   --  again after a restore, so that a list changed since is used.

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

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over    : Boolean := False;
   Restorable_Id : Rose.Objects.Capability_Identifier := 0;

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

   function Is_Address (Name : String) return Boolean;
   --  Name is an IPv4 address in dotted form, rather than a name to
   --  resolve.

   procedure Load_Defaults;
   --  Read the default servers from the library's list. If there is no
   --  list, or it can't be read, they are the built-in ones; a list with
   --  no names has none, and ntp asks only the network's servers.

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
   --  Find the server Name, open an endpoint to its NTP port, and send it
   --  a request. If that fails, or its address is another slot's, the
   --  slot is abandoned.

   procedure Refresh_Servers;
   --  Give the poller the network's time servers, and the defaults.

   procedure Reschedule;
   --  Set a timer for the poller's next event, unless one is set for
   --  that time or earlier.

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
      when others =>

         --  The clock refused it (ADR 0072, section 4): an administrator
         --  has to decide.

         NTP.Polling.Refused (Poller, Monotonic, Offset);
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
      Control         : out Rose.Capabilities.Capability)
   is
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

   ----------------
   -- Is_Address --
   ----------------

   function Is_Address (Name : String) return Boolean is
   begin
      return Name'Length > 0
        and then (for all Ch of Name => Ch in '0' .. '9' | '.');
   end Is_Address;

   -------------------
   -- Load_Defaults --
   -------------------

   procedure Load_Defaults is
      use type Rose.Capabilities.Capability;
      use type Ada.Streams.Stream_Element_Offset;
      package Directory_Client renames
        Rose.Interfaces.Files.Directory.Client;
      package Reader_Client renames
        Rose.Interfaces.Streams.Releasable_Reader.Client;

      Directory : Directory_Client.Directory_Client;
      Index     : Natural;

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

      if Library = Rose.Capabilities.Null_Capability then
         Use_Built_In;
         return;
      end if;

      Directory_Client.Open (Directory, Library);
      Index := Directory.Find_Entry (List_Name);
      if Index = 0 then
         Use_Built_In;
         return;
      end if;

      declare
         File   : Rose.Interfaces.Files.File.File_Object'Class :=
           Directory.Get_Ordinary_File (Index);
         Size   : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset'Min
             (NTP.Server_Lists.Max_Size,
              Ada.Streams.Stream_Element_Offset (File.Size));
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
            NTP.Server_Lists.Parse (Text, Defaults, Default_Count);
         end;
      end;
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
      declare
         Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Find_Host (Name);
      begin
         declare
            Address : constant String := Host.Address;
         begin

         --  Two names, such as two of the Pool's, can give one server,
         --  whose answers would agree with each other.

            if Address'Length > Max_Address_Length
              or else (for some Other in 1 .. Slot - 1 =>
                         Endpoints (Other).Address
                           (1 .. Endpoints (Other).Address_Length)
                         = Address)
            then
               Rose.System_Calls.Delete_Cap (Host.Host_Cap);
               NTP.Polling.Abandon (Poller, Slot);
               return;
            end if;

            Endpoint.Address (1 .. Address'Length) := Address;
            Endpoint.Address_Length := Address'Length;

            declare
               Service : Rose.Interfaces.Network.Service
                 .Service_Object'Class := Host.Get_Service (NTP_Port);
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
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "ntp: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Boolean'Read (Stream, Started);
      Boolean'Read (Stream, Restore_Pending);
      NTP.Polling.Poller'Read (Stream, Poller);

      Taken_Over := True;
   end Read_State;

   ---------------------
   -- Refresh_Servers --
   ---------------------

   procedure Refresh_Servers is
      Names : NTP.Polling.Name_Array
                (1 .. NTP.Polling.Max_Servers + Defaults'Length);
      Count : Natural := 0;
   begin
      begin
         for I in 1 .. Status.Time_Server_Count loop
            exit when Count = NTP.Polling.Max_Servers;
            declare
               Name : constant String := Status.Time_Server (I);
            begin
               if Name'Length in 1 .. NTP.Polling.Max_Name_Length then
                  Count := Count + 1;
                  Names (Count) := NTP.Polling.To_Name (Name);
               end if;
            end;
         end loop;
      exception
         when others =>

            --  net may be between restores, or gone: ask the defaults.

            null;
      end;

      for Name of Defaults (1 .. Default_Count) loop
         Count := Count + 1;
         Names (Count) := Name;
      end loop;

      NTP.Polling.Set_Servers (Poller, Names (1 .. Count));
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

      Restore_Pending := True;
      Defaults_Loaded := False;
      Timer_Due := NTP.Polling.Moment'Last;

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (1, Timer_Signal);
      begin
         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;
   end Restored;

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
         --  update: try again at the next timer.

         Close_Endpoints;
         if NTP.Polling.In_Round (Poller) then
            declare
               Ignored_Agreed : Boolean;
               Ignored_Offset : Nanoseconds;
            begin
               NTP.Polling.Finish_Round
                 (Poller, Last_Seen, True, Ignored_Agreed, Ignored_Offset);
            end;
         end if;
         declare
            Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
              Timer.Set_Timer
                (Rose.Words.Word (NTP.Polling.First_Interval / Millisecond),
                 Timer_Signal);
         begin
            Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         end;
   end Step;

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
   end Write_State;

end NTP.Server;
