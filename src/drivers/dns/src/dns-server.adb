with Interfaces;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.Random;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Network.Datagram.Client;
with Rose.Interfaces.Network.Host.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Server;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

with Net.Addresses;

with DNS.Messages;
with DNS.Resolvers;

package body DNS.Server is

   use type Rose.Capabilities.Capability;
   use type Interfaces.Unsigned_64;
   use type Net.IPv4_Address;
   use type DNS.Resolvers.Query_Id;
   use type DNS.Resolvers.Server_Count;
   use type DNS.Resolvers.Server_List;

   package Resolver_Server renames Rose.Interfaces.Network.Resolver.Server;
   package Datagram_Client renames Rose.Interfaces.Network.Datagram.Client;

   Datagram_Signal_Bit : constant := 8;
   Timer_Signal_Bit    : constant := 9;

   Milliseconds_Per_Tick : constant := 10;
   --  The kernel's tick is 10.000150 ms (the clock driver's
   --  Tick_Nanoseconds), which is near enough for a resolver's retries.

   Max_Host_Caps : constant := 64;
   --  The Host caps that dns keeps, one for each address it has given,
   --  so that each Resolve doesn't take a cap of its own. When they are
   --  all in use, the oldest is deleted.

   --  The datagram endpoints, one for each name server.

   type UDP_Transport is limited new DNS.Resolvers.Transport with null record;

   overriding procedure Send
     (Item   : in out UDP_Transport;
      Server : DNS.Resolvers.Server_Index;
      Data   : Octets);
   --  Send Data on the endpoint for Server. A datagram that can't be sent
   --  is lost, and the query is sent again later.

   --  The root object, Network.Resolver. It is told of a restore.

   type Resolver_Object is limited new Resolver_Server.Resolver_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Resolver_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability;

   overriding function Resolve
     (Item : in out Resolver_Object;
      Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  An address is given to Get_Host as it is. A name is looked up, from
   --  the cache if it has it, and otherwise the call is held until a
   --  name server answers, or none does.

   overriding procedure Restored (Item : in out Resolver_Object);
   --  The cache is emptied, and the queries in flight are sent again
   --  (DNS.Resolvers.Restored).

   type Endpoint_Record is
      record
         Open     : Boolean := False;
         Address  : IPv4_Address := 0;
         Cap      : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
         Datagram : Datagram_Client.Datagram_Client;
      end record;
   --  Cap is the endpoint's Datagram cap, which a new version takes over.

   type Host_Cap_Record is
      record
         Address : IPv4_Address := 0;
         Cap     : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
      end record;

   Context      : aliased Rose.Server.Server_Context;
   Transport    : aliased UDP_Transport;
   Resolver     : DNS.Resolvers.Resolver (Transport'Access);
   The_Resolver : aliased Resolver_Object;
   Hosts        : Rose.Interfaces.Network.Remote_Hosts.Client
                    .Remote_Hosts_Client;
   Status       : Rose.Interfaces.Network.Status.Client.Status_Client;
   Timer        : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Endpoints : array (DNS.Resolvers.Server_Index) of Endpoint_Record;

   Host_Caps     : array (1 .. Max_Host_Caps) of Host_Cap_Record;
   Host_Cap_Next : Positive := 1;
   --  Where the next Host cap goes, once they are all in use.

   Datagram_Signal : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
   Timer_Signal    : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;

   Invoke_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  Names in requests, and the text dns sends to net, go through the
   --  invoke buffer. dns has no standard streams, which would have given
   --  it one.

   Timer_Due : Time := Time'Last;
   --  When the earliest timer that is set will expire, or Time'Last if
   --  none is set. A timer that is no longer needed is left to expire.

   Unblocking : Boolean := False;
   --  Answer_Finished is running Resolve's held calls again: each takes
   --  the outcome of its query, rather than starting one.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the resolver with the identifiers
   --  below, which are the old version's.

   Resolver_Id   : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id : Rose.Objects.Capability_Identifier := 0;

   Taken_Servers : DNS.Resolvers.Server_List (DNS.Resolvers.Server_Index) :=
                     (others => 0);
   Taken_Count   : DNS.Resolvers.Server_Count := 0;
   --  The name servers of the version that this one took over from.

   Look_Up_Again : Boolean := False;
   --  This version took over, and the Resolve calls that moved to it
   --  haven't looked their names up again. The old version's queries
   --  didn't move, so at the first timer signal each of these calls
   --  starts its own.

   function Server_Name (Server : DNS.Resolvers.Server_Index) return String
   is ("name server" & DNS.Resolvers.Server_Index'Image (Server));
   --  The name of Server's Datagram cap, in the handover's named caps.

   procedure Answer_Finished;
   --  Answer the held Resolve calls whose queries have finished.

   function Host_For
     (Address : IPv4_Address)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  The Host for Address, from dns's Remote_Hosts. Raises if Address is
   --  outside its set.

   function Now return Time;
   --  The kernel's tick count, in milliseconds.

   procedure On_Datagram_Signal;
   --  Datagrams have arrived: give each to the resolver.

   procedure On_Timer_Signal;
   --  A timer has expired: let the resolver send again, or fail, what is
   --  due.

   function Random_16 return Interfaces.Unsigned_16;
   --  Two bytes from Rose.Random, for query identifiers that someone off
   --  the path shouldn't guess (ADR 0007, section 9).

   procedure Refresh_Servers;
   --  Read the name servers from net's Status, and if they have changed,
   --  open an endpoint for each, and give them to the resolver.

   procedure Reschedule;
   --  Set a timer for the resolver's next deadline, unless one is set for
   --  that time or earlier.

   ---------------------
   -- Answer_Finished --
   ---------------------

   procedure Answer_Finished is
   begin
      if not Resolver.Has_Finished then
         return;
      end if;

      Unblocking := True;
      Rose.Server.Unblock
        (Context, Rose.Interfaces.Network.Resolver.Resolve_Endpoint,
         Resolver_Server.Identifier_Of (Context, The_Resolver'Access));
      Unblocking := False;
      Resolver.Forget_Finished;
   end Answer_Finished;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Resolver        : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Last);

      --  The command's roles are Cap_Set_Service and, for Rose.Random,
      --  Entropy.Random_Service (#1876): its own caps are install caps,
      --  in the slots that dns.driver and the install put them in, which
      --  an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Create_Signal_Cap);

      Rose.Interfaces.Network.Remote_Hosts.Client.Open (Hosts, Hosts_Cap);
      Rose.Interfaces.Network.Status.Client.Open (Status, Status_Cap);
      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);

      --  The endpoints that a new version took over were Notified with
      --  the old version's signal, which moved to this one: its own
      --  signals use the same bits.

      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);
      Datagram_Signal :=
        Rose.System_Calls.Create_Signal_Cap (Datagram_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Signal_Bit, On_Timer_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Datagram_Signal_Bit, On_Datagram_Signal'Access);

      if Taken_Over then
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Resolver'Access, Restorable_Id);
         Resolver_Server.Attach (Context, The_Resolver'Access, Resolver_Id);
         DNS.Server.Resolver.Set_Servers (Taken_Servers (1 .. Taken_Count));

         --  The Resolve calls that moved here are deferred again only
         --  when this version serves its first call, so they look their
         --  names up again at a timer's signal.

         declare
            Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
              Timer.Set_Timer
                (Rose.Words.Word (Milliseconds_Per_Tick), Timer_Signal);
         begin
            Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         end;
         Look_Up_Again := True;
      else
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Resolver'Access);
         Resolver_Server.Publish (Context, The_Resolver'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Resolver := Resolver_Server.Cap_Of (Context, The_Resolver);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   --------------
   -- Host_For --
   --------------

   function Host_For
     (Address : IPv4_Address)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      Slot : Positive := Host_Cap_Next;
   begin
      for I in Host_Caps'Range loop
         if Host_Caps (I).Cap /= Rose.Capabilities.Null_Capability
           and then Host_Caps (I).Address = Address
         then
            return Rose.Interfaces.Network.Host.Client.From_Cap
              (Host_Caps (I).Cap);
         end if;
      end loop;

      for I in Host_Caps'Range loop
         if Host_Caps (I).Cap = Rose.Capabilities.Null_Capability then
            Slot := I;
            exit;
         end if;
      end loop;

      declare
         Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Hosts.Get_Host (Net.Addresses.Image (Address));
      begin
         if Host_Caps (Slot).Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Host_Caps (Slot).Cap);
            Host_Cap_Next := Slot mod Max_Host_Caps + 1;
         end if;
         Host_Caps (Slot) := (Address => Address, Cap => Host.Host_Cap);
         return Rose.Interfaces.Network.Host.Client.From_Cap
           (Host_Caps (Slot).Cap);
      end;
   end Host_For;

   ---------
   -- Now --
   ---------

   function Now return Time is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Program_Error with "dns: no tick count";
      end if;
      return (Time (Params.Data (0)) + Time (Params.Data (1)) * 2 ** 32)
        * Milliseconds_Per_Tick;
   end Now;

   ------------------------
   -- On_Datagram_Signal --
   ------------------------

   procedure On_Datagram_Signal is
      use type Net.Index;
   begin
      for Server in Endpoints'Range loop
         if Endpoints (Server).Open then
            declare
               Buffer : Octets (1 .. DNS.Messages.Max_Message_Size);
               Last   : Index;
            begin
               loop
                  begin
                     Endpoints (Server).Datagram.Receive (Buffer, Last);
                  exception
                     when others =>

                        --  The name server's port was unreachable, which
                        --  net reports once.

                        Last := 0;
                  end;
                  exit when Last < Buffer'First;
                  Resolver.Receive (Now, Server, Buffer (1 .. Last));
               end loop;
            end;
         end if;
      end loop;

      Answer_Finished;
      Reschedule;
   end On_Datagram_Signal;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
   begin
      Timer_Due := Time'Last;

      if Look_Up_Again then
         Look_Up_Again := False;
         Unblocking := True;
         Rose.Server.Unblock
           (Context, Rose.Interfaces.Network.Resolver.Resolve_Endpoint,
            Resolver_Server.Identifier_Of (Context, The_Resolver'Access));
         Unblocking := False;
      end if;

      if Resolver.Next_Deadline /= Time'Last then
         Refresh_Servers;
         Resolver.Tick (Now);
      end if;
      Answer_Finished;
      Reschedule;
   end On_Timer_Signal;

   ---------------
   -- Random_16 --
   ---------------

   function Random_16 return Interfaces.Unsigned_16 is
      use type Interfaces.Unsigned_16;
      Random : System.Storage_Elements.Storage_Array (1 .. 2);
   begin
      Rose.Random.Fill (Random);
      return Interfaces.Unsigned_16 (Random (1)) * 256
        + Interfaces.Unsigned_16 (Random (2));
   end Random_16;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "dns: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Resolver_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);

      DNS.Resolvers.Server_Count'Read (Stream, Taken_Count);
      for Server in 1 .. Taken_Count loop
         IPv4_Address'Read (Stream, Taken_Servers (Server));
         Endpoints (Server).Address := Taken_Servers (Server);
         Endpoints (Server).Cap := Named.Cap (Server_Name (Server));
         if Endpoints (Server).Cap /= Rose.Capabilities.Null_Capability
         then
            Datagram_Client.Open
              (Endpoints (Server).Datagram, Endpoints (Server).Cap);
            Endpoints (Server).Open := True;
         end if;
      end loop;

      Taken_Over := True;
   end Read_State;

   ---------------------
   -- Refresh_Servers --
   ---------------------

   procedure Refresh_Servers is
      List  : DNS.Resolvers.Server_List (DNS.Resolvers.Server_Index) :=
                (others => 0);
      Count : DNS.Resolvers.Server_Count := 0;
   begin
      begin
         for I in 1 .. Status.Name_Server_Count loop
            exit when Count = DNS.Resolvers.Server_Count'Last;
            declare
               Address : IPv4_Address;
               Valid   : Boolean;
            begin
               Net.Addresses.Parse (Status.Name_Server (I), Address, Valid);
               if Valid then
                  Count := Count + 1;
                  List (Count) := Address;
               end if;
            end;
         end loop;
      exception
         when others =>

            --  net may be between restores, or gone: keep what there is.

            return;
      end;

      if Resolver.Servers = List (1 .. Count) then
         return;
      end if;

      for Server in Endpoints'Range loop
         if Endpoints (Server).Open then
            begin
               Endpoints (Server).Datagram.Release;
            exception
               when others =>
                  null;
            end;
            Datagram_Client.Forget (Endpoints (Server).Datagram);
            Endpoints (Server).Open := False;
            Endpoints (Server).Address := 0;
            Endpoints (Server).Cap := Rose.Capabilities.Null_Capability;
         end if;
      end loop;

      for Server in 1 .. Count loop
         begin
            declare
               Host    : Rose.Interfaces.Network.Host.Host_Object'Class :=
                 Hosts.Get_Host (Net.Addresses.Image (List (Server)));
               Service : Rose.Interfaces.Network.Service.Service_Object'Class
                 := Host.Get_Service (53);
               Opened  : Rose.Interfaces.Network.Datagram
                 .Datagram_Object'Class := Service.Open_Datagram;
            begin
               Datagram_Client.Open
                 (Endpoints (Server).Datagram, Opened.Datagram_Cap);
               Endpoints (Server).Datagram.Notify (Datagram_Signal);
               Endpoints (Server).Open := True;
               Endpoints (Server).Address := List (Server);
               Endpoints (Server).Cap := Opened.Datagram_Cap;
               Rose.System_Calls.Delete_Cap (Service.Service_Cap);
               Rose.System_Calls.Delete_Cap (Host.Host_Cap);
            end;
         exception
            when others =>

               --  Outside dns's set, or net has too many endpoints: the
               --  queries for this server are lost, and go to the next.

               null;
         end;
      end loop;

      Resolver.Set_Servers (List (1 .. Count));
   end Refresh_Servers;

   ----------------
   -- Reschedule --
   ----------------

   procedure Reschedule is
      Deadline : constant Time := Resolver.Next_Deadline;
   begin
      if Deadline = Time'Last or else Deadline >= Timer_Due then
         return;
      end if;

      declare
         Current : constant Time := Now;
         Wait    : constant Time :=
           (if Deadline > Current then Deadline - Current else 0)
           + Milliseconds_Per_Tick;
         Handle  : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (Rose.Words.Word (Wait), Timer_Signal);
      begin

         --  The handle would only cancel the timer, and dns lets its
         --  timers expire.

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         Timer_Due := Deadline;
      end;
   end Reschedule;

   -------------
   -- Resolve --
   -------------

   overriding function Resolve
     (Item : in out Resolver_Object;
      Name : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      pragma Unreferenced (Item);
      use all type DNS.Resolvers.Outcome;
      use all type DNS.Resolvers.Failure_Kind;
      Text    : Name_Text;
      Valid   : Boolean;
      Query   : DNS.Resolvers.Query_Id;
      Found   : Boolean;
      Address : IPv4_Address;
   begin
      Net.Addresses.Parse (Name, Address, Valid);
      if Valid then
         return Host_For (Address);
      end if;

      Normalize (Name, Text, Valid);
      if not Valid then
         raise Constraint_Error with "dns: not a name: " & Name;
      end if;

      if Unblocking then
         Query := Resolver.Find (Text);
         if Query /= DNS.Resolvers.No_Query then
            case Resolver.State (Query) is
               when Waiting =>
                  null;
               when Answered =>
                  return Host_For (Resolver.Address (Query));
               when Failed =>
                  case Resolver.Failure (Query) is
                     when No_Such_Name =>
                        raise Constraint_Error
                          with "dns: no such name: " & Image (Text);
                     when No_Address =>
                        raise Constraint_Error
                          with "dns: " & Image (Text) & " has no address";
                     when No_Answer | No_Failure =>
                        raise Constraint_Error
                          with "dns: no answer for " & Image (Text);
                  end case;
            end case;

            Rose.Server.Block_Current_Request (Context);
            return Rose.Interfaces.Network.Host.Client.From_Cap
              (Rose.Capabilities.Null_Capability);
         end if;
      end if;

      Refresh_Servers;
      Resolver.Lookup
        (Now, Text, Random_16'Access, Query, Found, Address);

      if Found then
         return Host_For (Address);
      elsif Query = DNS.Resolvers.No_Query then
         raise Constraint_Error with "dns: too many names being looked up";
      end if;

      Reschedule;
      Rose.Server.Block_Current_Request (Context);
      return Rose.Interfaces.Network.Host.Client.From_Cap
        (Rose.Capabilities.Null_Capability);
   end Resolve;

   ------------------
   -- Resolver_Cap --
   ------------------

   overriding function Resolver_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability
   is (Resolver_Server.Cap_Of (Context, Item));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Resolver_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Resolver_Object) is
      pragma Unreferenced (Item);
   begin

      --  The kernel's tick count starts again at a restore, and the
      --  timers set before it were not saved, so every deadline starts
      --  again too. net keeps the endpoints, and their signal.

      Timer_Due := Time'Last;
      Resolver.Restored (Now);
      Reschedule;
   end Restored;

   ----------
   -- Send --
   ----------

   overriding procedure Send
     (Item   : in out UDP_Transport;
      Server : DNS.Resolvers.Server_Index;
      Data   : Octets)
   is
      pragma Unreferenced (Item);
   begin
      if Endpoints (Server).Open then
         Endpoints (Server).Datagram.Send (Data);
      end if;
   exception
      when others =>
         null;
   end Send;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      Servers : constant DNS.Resolvers.Server_List := Resolver.Servers;
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream, Resolver_Server.Identifier_Of (Context, The_Resolver'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Context, The_Resolver'Access));

      DNS.Resolvers.Server_Count'Write
        (Stream, DNS.Resolvers.Server_Count (Servers'Length));
      for Server in Servers'Range loop
         IPv4_Address'Write (Stream, Servers (Server));
         if Endpoints (Server).Open then
            Named.Add (Server_Name (Server), Endpoints (Server).Cap);
         end if;
      end loop;
   end Write_State;

end DNS.Server;
