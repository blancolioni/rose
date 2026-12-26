with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.Random;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap.Client;
with Rose.Interfaces.Devices.Network_Device.Client;
with Rose.Interfaces.Network.Connection.Client;
with Rose.Interfaces.Network.Connection.Server;
with Rose.Interfaces.Network.Datagram.Client;
with Rose.Interfaces.Network.Datagram.Server;
with Rose.Interfaces.Network.Host.Client;
with Rose.Interfaces.Network.Host.Server;
with Rose.Interfaces.Network.Listener.Client;
with Rose.Interfaces.Network.Listener.Server;
with Rose.Interfaces.Network.Local_Port.Client;
with Rose.Interfaces.Network.Local_Port.Server;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Remote_Hosts.Server;
with Rose.Interfaces.Network.Service.Client;
with Rose.Interfaces.Network.Service.Server;
with Rose.Interfaces.Network.Stack.Server;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;
with Rose.Interfaces.Time.Timer.Client;

with Net.Addresses;
with Net.Connections;
with Net.Datagrams;
with Net.DHCP;
with Net.DHCP_Clients;
with Net.Echoes;
with Net.Ethernet;
with Net.Links;
with Net.Pings;

package body Net.Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_64;
   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   package Stack_Server renames Rose.Interfaces.Network.Stack.Server;
   package Hosts_Server renames Rose.Interfaces.Network.Remote_Hosts.Server;
   package Host_Server renames Rose.Interfaces.Network.Host.Server;
   package Service_Server renames Rose.Interfaces.Network.Service.Server;
   package Datagram_Server renames Rose.Interfaces.Network.Datagram.Server;
   package Connection_Server renames
     Rose.Interfaces.Network.Connection.Server;
   package Listener_Server renames Rose.Interfaces.Network.Listener.Server;
   package Local_Port_Server renames
     Rose.Interfaces.Network.Local_Port.Server;

   use type Net.Connections.Connection_Id;
   use type Net.Connections.Listener_Id;

   Card_Signal_Bit  : constant := 8;
   Timer_Signal_Bit : constant := 9;
   Loop_Signal_Bit  : constant := 10;
   --  net raises its loop signal itself, when packets for the host wait
   --  in the link's loop queue (#1318). It has its own bit, not the
   --  card's, so that loopback works without a card.

   Max_Name_Servers : constant := 4;
   Max_Hosts        : constant := 256;
   Max_Sets         : constant := 32;
   Max_Services     : constant := 256;
   Max_Local_Ports  : constant := 64;
   --  The Host objects, one for each address that Get_Host has been
   --  asked for, the restricted Remote_Hosts objects, one for each
   --  network, the Service objects, one for each address and port that
   --  Get_Service has been asked for, and the Local_Port objects, one for
   --  each port that Get_Local_Port has been asked for. They hold
   --  authority, not state (ADR 0007, section 3), and are kept for good.

   Milliseconds_Per_Tick : constant := 10;
   --  The kernel's tick is 10.000150 ms (the clock driver's
   --  Tick_Nanoseconds), which is near enough for ARP's deadlines.

   --  The card, as the link sees it.

   type Card_Device is limited new Net.Links.Frame_Device with null record;

   overriding procedure Send_Frame
     (Device : in out Card_Device;
      Frame  : Octets);
   --  Send Frame through the card. A frame that the card refuses is lost,
   --  as on the wire.

   --  The root object, Network.Stack: the whole network and its
   --  configuration (#297). It is told of a restore.

   type Stack_Object is limited new Stack_Server.Stack_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Stack_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Full_Access_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Remote_Hosts_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Local_Ports_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Configuration_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Status_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Get_Host
     (Item    : in out Stack_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;

   overriding function Restrict
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;

   overriding function Get_Local_Port
     (Item : in out Stack_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class;
   --  Fails if Port is 0 or more than 65535.

   overriding function Local_Address
     (Item : in out Stack_Object)
      return String;

   overriding function Prefix_Length
     (Item : in out Stack_Object)
      return Natural;

   overriding function Gateway
     (Item : in out Stack_Object)
      return String;

   overriding function Name_Server_Count
     (Item : in out Stack_Object)
      return Natural;

   overriding function Name_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String;

   overriding function Time_Server_Count
     (Item : in out Stack_Object)
      return Natural;

   overriding function Time_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String;
   --  Only those that DHCP gave: ntp has its own default list (ADR
   --  0072, section 5).

   overriding procedure Set_Static
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural;
      Gateway       : String);

   overriding procedure Add_Name_Server
     (Item    : in out Stack_Object;
      Address : String);

   overriding procedure Use_Dhcp (Item : in out Stack_Object);

   overriding procedure Renew_Lease (Item : in out Stack_Object);

   overriding procedure Restored (Item : in out Stack_Object);
   --  The hosts on the link may have changed while the system was down,
   --  so the neighbours are forgotten, every echo that was waiting fails,
   --  and every TCP connection is reset, failing its held calls (ADR
   --  0007, section 6). Listeners are kept, with nothing waiting. The
   --  address is kept; DHCP's INIT-REBOOT will confirm it (#299).

   --  A set of remote addresses, after Restrict: the addresses on the
   --  network Network / Length, or none if Empty.

   type Hosts_Object is limited new Hosts_Server.Remote_Hosts_Interface with
      record
         Network : IPv4_Address := Any_Address;
         Length  : Net.Prefix_Length := 0;
         Empty   : Boolean := False;
      end record;

   overriding function Remote_Hosts_Cap
     (Item : in out Hosts_Object)
      return Rose.Capabilities.Capability;

   overriding function Get_Host
     (Item    : in out Hosts_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;

   overriding function Restrict
     (Item          : in out Hosts_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;

   type Hosts_Access is access all Hosts_Object;

   --  One remote address, on any port.

   type Host_Object is limited new Host_Server.Host_Interface with
      record
         Target : IPv4_Address := Any_Address;
         Id     : Net.Echoes.Host_Id := 1;
      end record;

   overriding function Host_Cap
     (Item : in out Host_Object)
      return Rose.Capabilities.Capability;

   overriding function Address (Item : in out Host_Object) return String;

   overriding function Get_Service
     (Item : in out Host_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Service.Service_Object'Class;
   --  Fails if Port is 0 or more than 65535.

   overriding function Echo
     (Item    : in out Host_Object;
      Timeout : Natural)
      return Natural;
   --  Send an echo request, and hold the call until the reply comes or
   --  Timeout milliseconds pass (#1072). Calls on one host are answered
   --  in the order they came in.

   type Host_Access is access all Host_Object;

   --  One port on one remote address.

   type Service_Object is limited new Service_Server.Service_Interface with
      record
         Target : IPv4_Address := Any_Address;
         Port   : Net.Datagrams.Port_Number := 0;
      end record;

   overriding function Service_Cap
     (Item : in out Service_Object)
      return Rose.Capabilities.Capability;

   overriding function Connect
     (Item : in out Service_Object)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class;
   --  Open a TCP connection (#301), and hold the call until it is open,
   --  or has failed: refused, unreachable, or with no answer to its SYN
   --  for 15 seconds. Calls on one service are answered in the order
   --  they came in.

   overriding function Open_Datagram
     (Item : in out Service_Object)
      return Rose.Interfaces.Network.Datagram.Datagram_Object'Class;
   --  A new endpoint for the service's address and port (#298). Fails if
   --  there are Net.Datagrams.Max_Endpoints open.

   type Service_Access is access all Service_Object;

   --  A datagram endpoint (#298), one for each of Net.Datagrams', with
   --  the same index. It is attached when the endpoint is opened, and
   --  detached when it is released, which rescinds its caps, so that
   --  none of them reaches the next endpoint with that index.

   type Datagram_Object is limited new Datagram_Server.Datagram_Interface with
      record
         Endpoint : Net.Datagrams.Endpoint_Id := Net.Datagrams.No_Endpoint;
         Target   : IPv4_Address := Any_Address;
         Port     : Net.Datagrams.Port_Number := 0;
         Notified : Boolean := False;
         Signal   : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
      end record;

   overriding function Datagram_Cap
     (Item : in out Datagram_Object)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Datagram_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Release (Item : in out Datagram_Object);
   --  Close the endpoint, free its port, and detach it.

   overriding procedure Send
     (Item   : in out Datagram_Object;
      Buffer : Ada.Streams.Stream_Element_Array);

   overriding procedure Receive
     (Item   : in out Datagram_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  Take the oldest datagram, or fail once if the far end refused one.
   --  With none, return nothing after Notify, and hold the call until one
   --  arrives before it (#1072). A held call fails if the endpoint is
   --  released.

   overriding procedure Notify
     (Item   : in out Datagram_Object;
      Signal : Rose.Capabilities.Capability);

   --  A TCP connection (#301), one for each of Net.Connections', with
   --  the same index. It is attached when Connect or Accept_Connection
   --  gives it out, and detached when it is released, which rescinds its
   --  caps and fails its held calls, so that none of them reaches the
   --  next connection with that index.

   type Connection_Object is
     limited new Connection_Server.Connection_Interface with
      record
         Id : Net.Connections.Connection_Id := Net.Connections.No_Connection;
      end record;

   overriding function Connection_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability;

   overriding function Stream_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability;

   overriding function Reader_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability;

   overriding function Writer_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Read
     (Item   : in out Connection_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  Take what has arrived. With nothing, hold the call until something
   --  does (#1072). Return nothing once the far end has closed its side
   --  and every byte it sent has been taken (ADR 0011). Fails if the
   --  connection has failed, or failed while the call was held.

   overriding procedure Write
     (Item   : in out Connection_Object;
      Buffer : Ada.Streams.Stream_Element_Array);
   --  Put all of Buffer in the send buffer, holding the call until it
   --  fits. Fails if the connection has failed.

   overriding procedure Release (Item : in out Connection_Object);
   --  Close the connection, and detach it. It sends what is buffered and
   --  then a FIN, or resets the connection if received data is unread.

   --  The right to listen on one port.

   type Local_Port_Object is
     limited new Local_Port_Server.Local_Port_Interface with
      record
         Port : Net.Connections.Port_Number := 0;
      end record;

   overriding function Local_Port_Cap
     (Item : in out Local_Port_Object)
      return Rose.Capabilities.Capability;

   overriding function Listen
     (Item : in out Local_Port_Object)
      return Rose.Interfaces.Network.Listener.Listener_Object'Class;
   --  Fails if something is listening on the port, or there are
   --  Net.Connections.Max_Listeners.

   type Local_Port_Access is access all Local_Port_Object;

   --  A listener, one for each of Net.Connections', with the same index,
   --  attached and detached as a connection is.

   type Listener_Object is
     limited new Listener_Server.Listener_Interface with
      record
         Id   : Net.Connections.Listener_Id := Net.Connections.No_Listener;
         Port : Net.Connections.Port_Number := 0;
      end record;

   overriding function Listener_Cap
     (Item : in out Listener_Object)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Listener_Object)
      return Rose.Capabilities.Capability;

   overriding function Accept_Connection
     (Item : in out Listener_Object)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class;
   --  The oldest connection that has finished its handshake, holding the
   --  call until there is one.

   overriding procedure Release (Item : in out Listener_Object);
   --  Stop listening, reset the connections that haven't been accepted,
   --  and detach the listener.

   Context   : aliased Rose.Server.Server_Context;
   Card      : Rose.Interfaces.Devices.Network_Device.Client
                 .Network_Device_Client;
   Device    : aliased Card_Device;
   Link      : aliased Net.Links.Link (Device'Access);
   Pinger    : Net.Pings.Pinger (Link'Access);
   Datagrams : Net.Datagrams.Endpoints (Link'Access);
   Connections : Net.Connections.Connections (Link'Access);
   DHCP      : aliased Net.DHCP_Clients.Client (Link'Access);
   The_Stack : aliased Stack_Object;
   Timer     : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Has_Card     : Boolean := False;
   Card_Signal  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Timer_Signal : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Loop_Signal  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;

   Timer_Due : Time := Time'Last;
   --  The deadline of the one timer that net has set, or Time'Last if
   --  none is set.

   Timer_Handle : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The cap that destroys that timer. Net keeps one timer at a time:
   --  when it left the ones it no longer needed to expire, every timer
   --  signal added another, and they filled the timer's queue (#2094).

   Name_Servers      : array (1 .. Max_Name_Servers) of IPv4_Address :=
                         (others => Any_Address);
   Name_Server_Total : Natural := 0;

   Hosts      : array (1 .. Max_Hosts) of Host_Access := (others => null);
   Host_Count : Natural := 0;
   Sets       : array (1 .. Max_Sets) of Hosts_Access := (others => null);
   Set_Count  : Natural := 0;

   Services      : array (1 .. Max_Services) of Service_Access :=
                     (others => null);
   Service_Count : Natural := 0;

   Endpoints : array (Net.Datagrams.Valid_Endpoint_Id)
     of aliased Datagram_Object;

   Connection_Objects : array (Net.Connections.Valid_Connection_Id)
     of aliased Connection_Object;
   Listener_Objects   : array (Net.Connections.Valid_Listener_Id)
     of aliased Listener_Object;

   Local_Ports      : array (1 .. Max_Local_Ports) of Local_Port_Access :=
                        (others => null);
   Local_Port_Count : Natural := 0;

   --  The connections that Connect has opened, and whose calls it holds
   --  until they are open or have failed, in the order the calls came in.
   --  A held call can be lost: its caller goes, or the deferred limit
   --  fails it. Its connection stays here, and as any of a service's
   --  connections will do for any of its callers, nothing says which one
   --  had no call. So each held call takes its service's oldest
   --  connection that has opened or failed, and once they have all run,
   --  those left over had no caller: Drop_Unclaimed closes them (#1391).

   type Pending_Connect is
      record
         Target : IPv4_Address := Any_Address;
         Port   : Net.Connections.Port_Number := 0;
         Id     : Net.Connections.Connection_Id :=
                    Net.Connections.No_Connection;
      end record;

   Pending       : array (1 .. Net.Connections.Max_Connections)
     of Pending_Connect;
   Pending_Count : Natural := 0;

   Resuming_Connects : Boolean := False;
   --  Answer_Connections is running Connect's held calls again: each
   --  takes its service's oldest pending connection that is no longer
   --  opening, rather than opening one.

   function Is_Opening (Id : Net.Connections.Valid_Connection_Id)
                        return Boolean
   is (Net.Connections.State (Connections, Id)
       in Net.Connections.Syn_Sent | Net.Connections.Syn_Received);

   procedure Drop_Unclaimed (Service : Service_Access);
   --  Close and forget the pending connections of Service that have
   --  opened or failed. Called once Service's held Connect calls have
   --  all run, when no caller is left for them.

   procedure Remove_Pending (Index : Positive);
   --  Take the entry at Index out of Pending.

   Unblocking : Boolean := False;
   --  Answer_Echoes is running Echo's held calls again: each takes its
   --  host's oldest echo if it has ended, rather than starting one.

   --  The test of a test install (self-tests on the kernel's command
   --  line): wait for DHCP to give QEMU's address, and ask for the
   --  gateway's.

   type Test_State is (Off, Waiting_Address, Waiting, Done);
   Test : Test_State := Off;

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  Addresses in requests go through the invoke buffer, and so does
   --  the old version's state at a handover.

   --  A handover (#1262).

   Format : constant Rose.Words.Word_32 := 2;
   --  The version of this server's part of the state. Format 2 added
   --  the DHCP lease's time servers (#1882); a state in format 1 is
   --  still read, without them.

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's, and opens their endpoints,
   --  listeners and connections again.

   Start_Again : Boolean := False;
   --  The Echo and Connect calls that the old version held moved here,
   --  and are held again once this version serves: at the first timer
   --  signal, they start again.

   subtype Object_Id is Rose.Objects.Capability_Identifier;

   Stack_Id      : Object_Id := 0;
   Restorable_Id : Object_Id := 0;

   Set_Ids        : array (1 .. Max_Sets) of Object_Id := (others => 0);
   Host_Ids       : array (1 .. Max_Hosts) of Object_Id := (others => 0);
   Service_Ids    : array (1 .. Max_Services) of Object_Id :=
                      (others => 0);
   Local_Port_Ids : array (1 .. Max_Local_Ports) of Object_Id :=
                      (others => 0);
   Endpoint_Ids   : array (Net.Datagrams.Valid_Endpoint_Id) of Object_Id :=
                      (others => 0);
   Endpoint_Ports : array (Net.Datagrams.Valid_Endpoint_Id)
     of Net.Datagrams.Port_Number := (others => 0);
   Listener_Ids   : array (Net.Connections.Valid_Listener_Id) of Object_Id
     := (others => 0);

   type Taken_Connection is
      record
         Remote      : IPv4_Address := Any_Address;
         Remote_Port : Net.Connections.Port_Number := 0;
         Local_Port  : Net.Connections.Port_Number := 0;
         Identifier  : Object_Id := 0;
      end record;

   Taken_Connections : array (Net.Connections.Valid_Connection_Id)
     of Taken_Connection;

   Taken_Has_Address : Boolean := False;
   Taken_Address     : IPv4_Address := Any_Address;
   Taken_Prefix      : Net.Prefix_Length := 0;
   Taken_Gateway     : IPv4_Address := Any_Address;

   function Endpoint_Name
     (Id : Net.Datagrams.Valid_Endpoint_Id)
      return String
   is ("datagram" & Net.Datagrams.Endpoint_Id'Image (Id));
   --  The name of the signal cap that endpoint Id's holder gave.

   procedure Take_Over;
   --  Attach the objects that Read_State read, with their identifiers,
   --  and open their endpoints, listeners and connections again.

   procedure Answer_Datagrams;
   --  Signal the holders of the endpoints that something has arrived for,
   --  and answer their held Receive calls.

   procedure Answer_Connections;
   --  Answer the held calls of the connections and listeners that have
   --  changed, and the held Connect calls of the services with a pending
   --  connection that has; then drop those services' unclaimed ones.

   procedure Answer_Echoes;
   --  Answer the held Echo calls of each host whose oldest echo has ended.

   procedure Check_Test;
   --  Report the gateway's address once the link knows it.

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean;
   --  True if Name is a word of the kernel's command line.

   function Host_For (Target : IPv4_Address) return Host_Access;
   --  The Host object for Target, made the first time it is asked for.
   --  Raises Constraint_Error if there are Max_Hosts already.

   function Host_In
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean;
      Text    : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  Get_Host on the set Network / Length, or no set if Empty.

   function Image (Address : IPv4_Address) return String
     renames Net.Addresses.Image;

   function Now return Time;
   --  The kernel's tick count, in milliseconds.

   procedure On_Card_Signal;
   --  Frames have arrived: give each to the link.

   procedure On_Loop_Signal;
   --  Packets for the host wait: deliver them, and answer what they end.

   procedure On_Timer_Signal;
   --  A timer has expired: let the link and the pinger do what is due.

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   function Parse (Text : String) return IPv4_Address;
   --  Text as an address. Raises Constraint_Error if it isn't one, so that
   --  the call that gave it fails.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it.

   procedure Arm_Timer (Deadline : Time);
   --  Destroy the timer that is set, if there is one, and set one for
   --  Deadline. If the timer refuses it, no timer is set, and the next
   --  Reschedule tries again.

   procedure Forget_Timer;
   --  The timer has fired, or is gone with a restore: delete its handle,
   --  whose other end the timer has deleted.

   procedure Reschedule;
   --  Set a timer for the next deadline of the link or the pinger, unless
   --  one is set for that time or earlier, and raise the loop signal if
   --  packets wait in the link's loop queue.

   function Random_16 return Interfaces.Unsigned_16;
   --  Two bytes from Rose.Random, which someone off the path shouldn't
   --  guess (#1260).

   function Random_32 return Interfaces.Unsigned_32;
   --  Four bytes from Rose.Random, for DHCP's transaction identifiers and
   --  TCP's initial sequence numbers: the random driver's, once it is
   --  seeded (#1876).

   function Restricted
     (Network       : IPv4_Address;
      Length        : Net.Prefix_Length;
      Empty         : Boolean;
      Text          : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   --  Restrict on the set Network / Length, or no set if Empty.

   function Set_For
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean)
      return Hosts_Access;
   --  The Remote_Hosts object for a set, made the first time it is asked
   --  for. Raises Constraint_Error if there are Max_Sets already.

   function Service_For
     (Target : IPv4_Address;
      Port   : Net.Datagrams.Port_Number)
      return Service_Access;
   --  The Service object for Target and Port, made the first time it is
   --  asked for. Raises Constraint_Error if there are Max_Services
   --  already.

   procedure Start_Test;

   function Failure_Text
     (Id : Net.Connections.Valid_Connection_Id)
      return String;
   --  Why the connection failed, for an exception's message.

   function Give_Connection
     (Id : Net.Connections.Valid_Connection_Id)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class;
   --  Attach the object for Id, and return its cap.

   function Local_Port_For
     (Port : Net.Connections.Port_Number)
      return Local_Port_Access;
   --  The Local_Port object for Port, made the first time it is asked
   --  for. Raises Constraint_Error if there are Max_Local_Ports already.

   function No_Connection_Yet
     return Rose.Interfaces.Network.Connection.Connection_Object'Class
   is (Rose.Interfaces.Network.Connection.Client.From_Cap
         (Rose.Capabilities.Null_Capability));
   --  What a held Connect or Accept_Connection returns, which is never
   --  sent.

   -----------------------
   -- Accept_Connection --
   -----------------------

   overriding function Accept_Connection
     (Item : in out Listener_Object)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class
   is
      Id : Net.Connections.Connection_Id;
   begin
      if Item.Id = Net.Connections.No_Listener then
         raise Constraint_Error with "net: the listener is released";
      end if;

      Connections.Take_Accepted (Item.Id, Id);
      if Id = Net.Connections.No_Connection then
         Rose.Server.Block_Current_Request (Context);
         return No_Connection_Yet;
      end if;

      return Give_Connection (Id);
   end Accept_Connection;
   ---------------------
   -- Add_Name_Server --
   ---------------------

   overriding procedure Add_Name_Server
     (Item    : in out Stack_Object;
      Address : String)
   is
      pragma Unreferenced (Item);
      Server : constant IPv4_Address := Parse (Address);
   begin
      if Name_Server_Total = Max_Name_Servers then
         raise Constraint_Error with "net: too many name servers";
      end if;
      Name_Server_Total := Name_Server_Total + 1;
      Name_Servers (Name_Server_Total) := Server;
   end Add_Name_Server;

   -------------
   -- Address --
   -------------

   overriding function Address (Item : in out Host_Object) return String is
   begin
      return Image (Item.Target);
   end Address;

   ------------------------
   -- Answer_Connections --
   ------------------------

   procedure Answer_Connections is
      Changed : array (Net.Connections.Valid_Connection_Id) of Boolean :=
                  (others => False);
      Waiting : array (1 .. Net.Connections.Max_Connections)
        of Service_Access := (others => null);
      Count   : Natural := 0;
   begin
      if not Connections.Has_Changed then
         return;
      end if;

      Connections.Clear_Changed;

      for Id in Changed'Range loop
         Connections.Take_Changed (Id, Changed (Id));
         if Changed (Id) and then Connection_Objects (Id).Id = Id then
            declare
               Identifier : constant Rose.Objects.Capability_Identifier :=
                 Connection_Server.Identifier_Of
                   (Context, Connection_Objects (Id)'Access);
            begin
               Rose.Server.Unblock
                 (Context, Rose.Interfaces.Network.Connection.Read_Endpoint,
                  Identifier);
               Rose.Server.Unblock
                 (Context, Rose.Interfaces.Network.Connection.Write_Endpoint,
                  Identifier);
            end;
         end if;
      end loop;

      --  Connect's held calls change Pending as they are answered, so the
      --  services are found first.

      for I in 1 .. Pending_Count loop
         if Changed (Pending (I).Id) then
            declare
               Service : constant Service_Access :=
                 Service_For (Pending (I).Target, Pending (I).Port);
            begin
               if (for all J in 1 .. Count => Waiting (J) /= Service) then
                  Count := Count + 1;
                  Waiting (Count) := Service;
               end if;
            end;
         end if;
      end loop;

      for I in 1 .. Count loop
         Resuming_Connects := True;
         Rose.Server.Unblock
           (Context, Rose.Interfaces.Network.Service.Connect_Endpoint,
            Service_Server.Identifier_Of (Context, Waiting (I)));
         Resuming_Connects := False;
         Drop_Unclaimed (Waiting (I));
      end loop;

      for L in Listener_Objects'Range loop
         declare
            Ready : Boolean;
         begin
            Connections.Take_Listener_Changed (L, Ready);
            if Ready and then Listener_Objects (L).Id = L then
               Rose.Server.Unblock
                 (Context,
                  Rose.Interfaces.Network.Listener.Accept_Connection_Endpoint,
                  Listener_Server.Identifier_Of
                    (Context, Listener_Objects (L)'Access));
            end if;
         end;
      end loop;
   end Answer_Connections;
   ----------------------
   -- Answer_Datagrams --
   ----------------------

   procedure Answer_Datagrams is
      use type Net.Datagrams.Endpoint_Id;
   begin
      if not Datagrams.Has_Arrived then
         return;
      end if;

      Datagrams.Clear_Arrived;

      for Id in Endpoints'Range loop
         declare
            Item    : Datagram_Object renames Endpoints (Id);
            Arrived : Boolean;
         begin
            Datagrams.Take_Arrived (Id, Arrived);
            if Arrived and then Item.Endpoint /= Net.Datagrams.No_Endpoint
            then
               if Item.Signal /= Rose.Capabilities.Null_Capability then
                  declare
                     Params : aliased Rose.Invocation.Invocation_Record;
                  begin
                     Rose.System_Calls.Initialize_Send (Params, Item.Signal);
                     Rose.System_Calls.Invoke_Capability (Params);
                  end;
               end if;

               Rose.Server.Unblock
                 (Context, Rose.Interfaces.Network.Datagram.Receive_Endpoint,
                  Datagram_Server.Identifier_Of (Context, Item'Access));
            end if;
         end;
      end loop;
   end Answer_Datagrams;

   -------------------
   -- Answer_Echoes --
   -------------------

   procedure Answer_Echoes is
   begin
      if not Pinger.Has_Ended then
         return;
      end if;

      Pinger.Clear_Ended;

      --  A call held for an echo whose caller has gone stays in the
      --  table until it is taken, which only another call on that host
      --  does, so the table can fill: Max_Echoes is the limit.

      for I in 1 .. Host_Count loop
         if Pinger.Oldest_Has_Ended (I) then
            Unblocking := True;
            Rose.Server.Unblock
              (Context, Rose.Interfaces.Network.Host.Echo_Endpoint,
               Host_Server.Identifier_Of (Context, Hosts (I)));
            Unblocking := False;
         end if;
      end loop;
   end Answer_Echoes;

   ---------------
   -- Arm_Timer --
   ---------------

   procedure Arm_Timer (Deadline : Time) is
      Current : constant Time := Now;
      Wait    : constant Time :=
        (if Deadline > Current then Deadline - Current else 0)
        + Milliseconds_Per_Tick;
      --  A tick more, so that the deadline has passed when the timer
      --  expires, even after rounding.
   begin
      if Timer_Handle /= Rose.Capabilities.Null_Capability then
         declare
            Handle : Rose.Interfaces.Caps.Cap.Client.Cap_Client :=
              Rose.Interfaces.Caps.Cap.Client.From_Cap (Timer_Handle);
         begin
            begin
               Handle.Destroy;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>

                  --  It fired as it was replaced, and the timer deleted
                  --  its end. Its signal comes before the deadline of
                  --  the next, so On_Timer_Signal knows it for a stale
                  --  one.

                  null;
            end;

            --  Close deletes the handle, and the caps that Destroy
            --  fetched to make its call.

            Rose.Interfaces.Caps.Cap.Client.Close (Handle);
         end;
         Timer_Handle := Rose.Capabilities.Null_Capability;
      end if;

      declare
         Handle : constant Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (Rose.Words.Word (Wait), Timer_Signal);
      begin
         Timer_Handle := Handle.Cap_Cap;
         Timer_Due := Deadline;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>

         --  The timer's queue is full (#2093). With no timer set, the
         --  next frame, call or signal tries again.

         Timer_Due := Time'Last;
   end Arm_Timer;

   ----------------
   -- Check_Test --
   ----------------

   procedure Check_Test is
      MAC   : MAC_Address;
      Found : Boolean;
   begin
      if Test = Waiting_Address and then Link.Has_Address then
         Put_Line ("net test: address " & Image (Link.Address)
                   & " via " & Image (Link.Gateway) & ": ok");
         Test := Waiting;
         Link.Probe (Now, Link.Gateway);
      end if;

      if Test = Waiting then
         Link.Lookup (Link.Gateway, MAC, Found);
         if Found then
            Put_Line ("net test: gateway " & Image (Link.Gateway)
                      & " is at " & Net.Addresses.Image (MAC) & ": ok");
            Test := Done;
         end if;
      end if;
   end Check_Test;

   -----------------------
   -- Configuration_Cap --
   -----------------------

   overriding function Configuration_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Stack.Configuration_Interface));

   -------------
   -- Connect --
   -------------

   overriding function Connect
     (Item : in out Service_Object)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class
   is
      use Net.Connections;
      Id : Connection_Id;
   begin
      if Resuming_Connects then
         for I in 1 .. Pending_Count loop
            if Pending (I).Target = Item.Target
              and then Pending (I).Port = Item.Port
              and then not Is_Opening (Pending (I).Id)
            then
               Id := Pending (I).Id;
               Remove_Pending (I);

               if State (Connections, Id) = Closed then
                  declare
                     Reason : constant String := Failure_Text (Id);
                  begin
                     Close (Connections, Now, Id);
                     Reschedule;
                     raise Constraint_Error
                       with "net: " & Image (Item.Target) & " port"
                       & Natural'Image (Natural (Item.Port)) & ": " & Reason;
                  end;
               end if;

               return Give_Connection (Id);
            end if;
         end loop;

         --  Every connection of the service is still opening.

         if (for some I in 1 .. Pending_Count =>
               Pending (I).Target = Item.Target
             and then Pending (I).Port = Item.Port)
         then
            Rose.Server.Block_Current_Request (Context);
            return No_Connection_Yet;
         end if;

         raise Program_Error with "net: no connection pending";
      end if;

      if Pending_Count = Pending'Last then
         raise Constraint_Error with "net: too many connections opening";
      end if;

      Open (Connections, Now, Item.Target, Item.Port, Id);
      if Id = No_Connection then
         raise Constraint_Error with "net: too many connections";
      end if;

      Pending_Count := Pending_Count + 1;
      Pending (Pending_Count) := (Item.Target, Item.Port, Id);
      Reschedule;
      Rose.Server.Block_Current_Request (Context);
      return No_Connection_Yet;
   end Connect;

   --------------------
   -- Connection_Cap --
   --------------------

   overriding function Connection_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability
   is (Connection_Server.Cap_Of (Context, Item));
   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Stack           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      Has_Console : Boolean;
      MAC         : Rose.Words.Word_64 := 0;
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command's roles are Cap_Set_Service and, for Rose.Random,
      --  Entropy.Random_Service (#1876): its own caps are install caps,
      --  in the slots that net.driver and the install put them in, which
      --  an update keeps (#1262).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Rescind_Cap     => Rescind_Cap,
         Create_Signal   => Create_Signal_Cap);

      Has_Console := Open_Console;

      if Taken_Over then
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Stack'Access, Restorable_Id);
      else
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Stack'Access);
      end if;

      --  Each connection can hold a Read and a Write, each listener an
      --  Accept_Connection, and each opening connection a Connect, as
      --  well as the datagram endpoints' Receives and the hosts' Echoes.

      Rose.Server.Set_Deferred_Limit (Context, 128);

      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);
      Card_Signal := Rose.System_Calls.Create_Signal_Cap (Card_Signal_Bit);
      Loop_Signal := Rose.System_Calls.Create_Signal_Cap (Loop_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Signal_Bit, On_Timer_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Card_Signal_Bit, On_Card_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Loop_Signal_Bit, On_Loop_Signal'Access);

      --  The card's process serves Network_Device with or without a
      --  card, and gives a MAC address of 0 without one.

      begin
         Rose.Interfaces.Devices.Network_Device.Client.Open
           (Card, Card_Cap);
         MAC := Card.Mac_Address;
      exception
         when others =>
            MAC := 0;
      end;

      Has_Card := MAC /= 0;
      if Has_Card then
         Link.Start (MAC_Address (MAC and 16#FFFF_FFFF_FFFF#));
         Card.Notify (Card_Signal);
      end if;

      --  Without the random driver, Rose.Random's values come from
      --  RDRAND, or, without it, from the timestamp counter, which someone
      --  can estimate. Say so once (ADR 0007, section 9; #1260, #1876).

      if Has_Console and then not Rose.Random.Has_Service then
         Put_Line ("net: no random driver; ports and TCP sequence numbers"
                   & " come from "
                   & (if Rose.Random.Has_Hardware then "RDRAND"
                      else "the timestamp counter, and can be guessed"));
      end if;

      --  Echo requests carry an identifier that someone off the path
      --  shouldn't guess, so that they can't forge replies (#1260).

      Pinger.Start (Random_16);
      Datagrams.Start;
      Connections.Start (Random_32'Access);
      Datagrams.Set_Port_Receiver
        (Net.DHCP.Client_Port, DHCP'Access);

      if Taken_Over then
         Stack_Server.Attach (Context, The_Stack'Access, Stack_Id);
         Take_Over;
      else
         Stack_Server.Publish (Context, The_Stack'Access);

         --  net configures itself (#299), as soon as it has a card.

         if Has_Card then
            DHCP.Start (Now, Random_32'Access);
         end if;

         if Has_Card and then Has_Console
           and then Has_Argument (Command_Line_Cap, "self-tests")
         then
            Start_Test;
         end if;
      end if;

      Reschedule;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Stack := Stack_Server.Cap_Of (Context, The_Stack);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------------
   -- Datagram_Cap --
   ------------------

   overriding function Datagram_Cap
     (Item : in out Datagram_Object)
      return Rose.Capabilities.Capability
   is (Datagram_Server.Cap_Of (Context, Item));

   --------------------
   -- Drop_Unclaimed --
   --------------------

   procedure Drop_Unclaimed (Service : Service_Access) is
      I       : Positive := 1;
      Dropped : Boolean := False;
   begin
      while I <= Pending_Count loop
         if Pending (I).Target = Service.Target
           and then Pending (I).Port = Service.Port
           and then not Is_Opening (Pending (I).Id)
         then
            Net.Connections.Close (Connections, Now, Pending (I).Id);
            Remove_Pending (I);
            Dropped := True;
         else
            I := I + 1;
         end if;
      end loop;

      if Dropped then
         Reschedule;
      end if;
   end Drop_Unclaimed;

   ----------
   -- Echo --
   ----------

   overriding function Echo
     (Item    : in out Host_Object;
      Timeout : Natural)
      return Natural
   is
      use type Net.Echoes.Outcome;
   begin
      if Unblocking then
         declare
            Result     : Net.Echoes.Outcome;
            Round_Trip : Time;
         begin
            Pinger.Take_Oldest (Item.Id, Result, Round_Trip);
            case Result is
               when Net.Echoes.Waiting =>
                  Rose.Server.Block_Current_Request (Context);
                  return 0;
               when Net.Echoes.Replied =>
                  return Natural (Round_Trip);
               when Net.Echoes.Failed =>
                  raise Constraint_Error
                    with "net: " & Image (Item.Target) & " is unreachable";
               when Net.Echoes.Timed_Out =>
                  raise Constraint_Error
                    with "net: no reply from " & Image (Item.Target);
            end case;
         end;
      end if;

      declare
         Started : Boolean;
      begin
         Pinger.Echo
           (Now, Item.Id, Item.Target, Time (Timeout), Started);
         if not Started then
            raise Constraint_Error
              with "net: cannot send to " & Image (Item.Target);
         end if;
      end;

      Reschedule;
      Rose.Server.Block_Current_Request (Context);
      return 0;
   end Echo;

   ------------------
   -- Failure_Text --
   ------------------

   function Failure_Text
     (Id : Net.Connections.Valid_Connection_Id)
      return String
   is
   begin
      case Connections.Failure (Id) is
         when Net.Connections.None =>
            return "the connection is closed";
         when Net.Connections.Refused =>
            return "the connection was refused";
         when Net.Connections.Unreachable =>
            return "the host is unreachable";
         when Net.Connections.Timed_Out =>
            return "the connection timed out";
         when Net.Connections.Reset =>
            return "the connection was reset";
      end case;
   end Failure_Text;

   ------------------
   -- Forget_Timer --
   ------------------

   procedure Forget_Timer is
   begin
      if Timer_Handle /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Timer_Handle);
         Timer_Handle := Rose.Capabilities.Null_Capability;
      end if;
      Timer_Due := Time'Last;
   end Forget_Timer;

   ---------------------
   -- Full_Access_Cap --
   ---------------------

   overriding function Full_Access_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Full_Access_Interface));

   -------------
   -- Gateway --
   -------------

   overriding function Gateway
     (Item : in out Stack_Object)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Link.Has_Address and then Link.Gateway /= Any_Address then
         return Image (Link.Gateway);
      else
         return "";
      end if;
   end Gateway;

   --------------
   -- Get_Host --
   --------------

   overriding function Get_Host
     (Item    : in out Stack_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Host_In (Any_Address, 0, False, Address);
   end Get_Host;

   --------------
   -- Get_Host --
   --------------

   overriding function Get_Host
     (Item    : in out Hosts_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
   begin
      return Host_In (Item.Network, Item.Length, Item.Empty, Address);
   end Get_Host;

   --------------------
   -- Get_Local_Port --
   --------------------

   overriding function Get_Local_Port
     (Item : in out Stack_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if Port = 0
        or else Port > Natural (Net.Connections.Port_Number'Last)
      then
         raise Constraint_Error with "net: no port" & Natural'Image (Port);
      end if;

      return Rose.Interfaces.Network.Local_Port.Client.From_Cap
        (Local_Port_Server.Cap_Of
           (Context,
            Local_Port_For (Net.Connections.Port_Number (Port)).all));
   end Get_Local_Port;

   -----------------
   -- Get_Service --
   -----------------

   overriding function Get_Service
     (Item : in out Host_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Service.Service_Object'Class
   is
   begin
      if Port = 0 or else Port > Natural (Net.Datagrams.Port_Number'Last)
      then
         raise Constraint_Error with "net: no port" & Natural'Image (Port);
      end if;

      return Rose.Interfaces.Network.Service.Client.From_Cap
        (Service_Server.Cap_Of
           (Context,
            Service_For (Item.Target, Net.Datagrams.Port_Number (Port)).all));
   end Get_Service;

   ---------------------
   -- Give_Connection --
   ---------------------

   function Give_Connection
     (Id : Net.Connections.Valid_Connection_Id)
      return Rose.Interfaces.Network.Connection.Connection_Object'Class
   is
      Object : Connection_Object renames Connection_Objects (Id);
   begin
      Object.Id := Id;
      Connection_Server.Attach (Context, Object'Access);
      return Rose.Interfaces.Network.Connection.Client.From_Cap
        (Connection_Server.Cap_Of (Context, Object));
   end Give_Connection;
   ------------------
   -- Has_Argument --
   ------------------

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean
   is
      use System.Storage_Elements;
      use type Rose.Words.Word;

      Header_Size : constant := 8;
      --  A tag starts with its type and its size, each four bytes. The
      --  command line's text follows, ending with a zero byte.

      Tag    : Storage_Array (1 .. 512) := (others => 0);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Storage_Count;
      Start  : Storage_Offset;
   begin
      Rose.System_Calls.Initialize_Send (Params, Command_Line);
      Rose.System_Calls.Send_Buffer
        (Params, Tag'Length, Tag'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) <= Header_Size
      then
         return False;
      end if;

      Size :=
        Storage_Count'Min (Tag'Length, Storage_Count (Params.Data (0)));

      Start := Tag'First + Header_Size;
      while Start <= Size loop
         declare
            Finish : Storage_Offset := Start;
         begin
            while Finish <= Size
              and then Tag (Finish) /= 0
              and then Tag (Finish) /= Character'Pos (' ')
            loop
               Finish := Finish + 1;
            end loop;

            if Natural (Finish - Start) = Name'Length then
               declare
                  Same : Boolean := True;
               begin
                  for I in Name'Range loop
                     if Tag (Start + Storage_Offset (I - Name'First))
                       /= Character'Pos (Name (I))
                     then
                        Same := False;
                     end if;
                  end loop;
                  if Same then
                     return True;
                  end if;
               end;
            end if;

            exit when Finish > Size or else Tag (Finish) = 0;
            Start := Finish + 1;
         end;
      end loop;

      return False;
   end Has_Argument;

   --------------
   -- Host_Cap --
   --------------

   overriding function Host_Cap
     (Item : in out Host_Object)
      return Rose.Capabilities.Capability
   is (Host_Server.Cap_Of (Context, Item));

   --------------
   -- Host_For --
   --------------

   function Host_For (Target : IPv4_Address) return Host_Access is
   begin
      for I in 1 .. Host_Count loop
         if Hosts (I).Target = Target then
            return Hosts (I);
         end if;
      end loop;

      if Host_Count = Max_Hosts then
         raise Constraint_Error with "net: too many hosts";
      end if;

      Host_Count := Host_Count + 1;
      Hosts (Host_Count) :=
        new Host_Object'(Target => Target, Id => Host_Count);
      Host_Server.Attach (Context, Hosts (Host_Count));
      return Hosts (Host_Count);
   end Host_For;

   -------------
   -- Host_In --
   -------------

   function Host_In
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean;
      Text    : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      Target : constant IPv4_Address := Parse (Text);
   begin
      if Empty or else not Net.Addresses.On_Link (Target, Network, Length)
      then
         raise Constraint_Error with "net: " & Text & " is not allowed";
      end if;

      return Rose.Interfaces.Network.Host.Client.From_Cap
        (Host_Server.Cap_Of (Context, Host_For (Target).all));
   end Host_In;

   ------------
   -- Listen --
   ------------

   overriding function Listen
     (Item : in out Local_Port_Object)
      return Rose.Interfaces.Network.Listener.Listener_Object'Class
   is
      Id : Net.Connections.Listener_Id;
   begin
      Connections.Listen (Item.Port, Id);
      if Id = Net.Connections.No_Listener then
         raise Constraint_Error
           with "net: cannot listen on port"
           & Natural'Image (Natural (Item.Port));
      end if;

      declare
         Object : Listener_Object renames Listener_Objects (Id);
      begin
         Object.Id := Id;
         Object.Port := Item.Port;
         Listener_Server.Attach (Context, Object'Access);
         return Rose.Interfaces.Network.Listener.Client.From_Cap
           (Listener_Server.Cap_Of (Context, Object));
      end;
   end Listen;
   ------------------
   -- Listener_Cap --
   ------------------

   overriding function Listener_Cap
     (Item : in out Listener_Object)
      return Rose.Capabilities.Capability
   is (Listener_Server.Cap_Of (Context, Item));
   -------------------
   -- Local_Address --
   -------------------

   overriding function Local_Address
     (Item : in out Stack_Object)
      return String
   is
      pragma Unreferenced (Item);
   begin
      return (if Link.Has_Address then Image (Link.Address) else "");
   end Local_Address;

   --------------------
   -- Local_Port_Cap --
   --------------------

   overriding function Local_Port_Cap
     (Item : in out Local_Port_Object)
      return Rose.Capabilities.Capability
   is (Local_Port_Server.Cap_Of (Context, Item));
   --------------------
   -- Local_Port_For --
   --------------------

   function Local_Port_For
     (Port : Net.Connections.Port_Number)
      return Local_Port_Access
   is
   begin
      for I in 1 .. Local_Port_Count loop
         if Local_Ports (I).Port = Port then
            return Local_Ports (I);
         end if;
      end loop;

      if Local_Port_Count = Max_Local_Ports then
         raise Constraint_Error with "net: too many local ports";
      end if;

      Local_Port_Count := Local_Port_Count + 1;
      Local_Ports (Local_Port_Count) := new Local_Port_Object'(Port => Port);
      Local_Port_Server.Attach (Context, Local_Ports (Local_Port_Count));
      return Local_Ports (Local_Port_Count);
   end Local_Port_For;
   ---------------------
   -- Local_Ports_Cap --
   ---------------------

   overriding function Local_Ports_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Local_Ports_Interface));

   -----------------
   -- Name_Server --
   -----------------

   overriding function Name_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Index <= DHCP.Name_Server_Count then
         return Image (DHCP.Name_Server (Index));
      elsif Index - DHCP.Name_Server_Count > Name_Server_Total then
         raise Constraint_Error with "net: no such name server";
      end if;
      return Image (Name_Servers (Index - DHCP.Name_Server_Count));
   end Name_Server;

   -----------------------
   -- Name_Server_Count --
   -----------------------

   overriding function Name_Server_Count
     (Item : in out Stack_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return DHCP.Name_Server_Count + Name_Server_Total;
   end Name_Server_Count;

   ------------
   -- Notify --
   ------------

   overriding procedure Notify
     (Item   : in out Datagram_Object;
      Signal : Rose.Capabilities.Capability)
   is
   begin
      if Item.Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Item.Signal);
      end if;
      Item.Signal := Signal;
      Item.Notified := True;
   end Notify;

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
         raise Program_Error with "net: no tick count";
      end if;
      return (Time (Params.Data (0)) + Time (Params.Data (1)) * 2 ** 32)
        * Milliseconds_Per_Tick;
   end Now;

   --------------------
   -- On_Card_Signal --
   --------------------

   procedure On_Card_Signal is
      Frame : Octets (1 .. Net.Ethernet.Max_Frame_Size);
      Last  : Index;
   begin
      if not Has_Card then
         return;
      end if;

      loop
         Card.Receive_Frame (Frame, Last);
         exit when Last < Frame'First;
         Link.Receive_Frame (Now, Frame (1 .. Last));
      end loop;

      Check_Test;
      Answer_Echoes;
      Answer_Datagrams;
      Answer_Connections;
      Reschedule;
   end On_Card_Signal;

   --------------------
   -- On_Loop_Signal --
   --------------------

   procedure On_Loop_Signal is
   begin
      Link.Deliver_Looped (Now);
      Answer_Echoes;
      Answer_Datagrams;
      Answer_Connections;
      Reschedule;
   end On_Loop_Signal;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
      Current : constant Time := Now;
   begin

      --  The timer that is set fires at its deadline or after it. A
      --  signal before then is from one that fired as Arm_Timer replaced
      --  it, and the one that is set stays.

      if Timer_Handle /= Rose.Capabilities.Null_Capability
        and then Current >= Timer_Due
      then
         Forget_Timer;
      end if;

      if Start_Again then
         Start_Again := False;
         for I in 1 .. Host_Count loop
            Rose.Server.Unblock
              (Context, Rose.Interfaces.Network.Host.Echo_Endpoint,
               Host_Server.Identifier_Of (Context, Hosts (I)));
         end loop;
         for I in 1 .. Service_Count loop
            Rose.Server.Unblock
              (Context, Rose.Interfaces.Network.Service.Connect_Endpoint,
               Service_Server.Identifier_Of (Context, Services (I)));
         end loop;
      end if;

      Link.Tick (Current);
      Pinger.Tick (Current);
      DHCP.Tick (Current);
      Connections.Tick (Current);
      Check_Test;
      Answer_Echoes;
      Answer_Datagrams;
      Answer_Connections;
      Reschedule;
   end On_Timer_Signal;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Console_Writer_Cap,
                   Rose.Interfaces.Streams.Writer.Write_Endpoint);
      --  The console's Writer interface gives its Write cap
      --  by binding (#2206).
   begin
      if Write /= Rose.Capabilities.Null_Capability then
         Rose.Standard_Streams.Set (Standard_Output => Write);
         return True;
      else
         return False;
      end if;
   end Open_Console;

   -------------------
   -- Open_Datagram --
   -------------------

   overriding function Open_Datagram
     (Item : in out Service_Object)
      return Rose.Interfaces.Network.Datagram.Datagram_Object'Class
   is
      use type Net.Datagrams.Endpoint_Id;
      Id : Net.Datagrams.Endpoint_Id;
   begin
      Datagrams.Open (Item.Target, Item.Port, Random_16, Id);
      if Id = Net.Datagrams.No_Endpoint then
         raise Constraint_Error with "net: too many datagram endpoints";
      end if;

      declare
         Endpoint : Datagram_Object renames Endpoints (Id);
      begin
         Endpoint.Endpoint := Id;
         Endpoint.Target := Item.Target;
         Endpoint.Port := Item.Port;
         Endpoint.Notified := False;
         Endpoint.Signal := Rose.Capabilities.Null_Capability;
         Datagram_Server.Attach (Context, Endpoint'Access);
         return Rose.Interfaces.Network.Datagram.Client.From_Cap
           (Datagram_Server.Cap_Of (Context, Endpoint));
      end;
   end Open_Datagram;

   -----------
   -- Parse --
   -----------

   function Parse (Text : String) return IPv4_Address is
      Address : IPv4_Address;
      Valid   : Boolean;
   begin
      Net.Addresses.Parse (Text, Address, Valid);
      if not Valid then
         raise Constraint_Error with "net: not an address: " & Text;
      end if;
      return Address;
   end Parse;

   -------------------
   -- Prefix_Length --
   -------------------

   overriding function Prefix_Length
     (Item : in out Stack_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return (if Link.Has_Address then Link.Prefix else 0);
   end Prefix_Length;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      Ada.Text_IO.Put_Line (Text);
      Ada.Text_IO.Flush;
   end Put_Line;

   ---------------
   -- Random_16 --
   ---------------

   function Random_16 return Interfaces.Unsigned_16 is
      Random : System.Storage_Elements.Storage_Array (1 .. 2);
   begin
      Rose.Random.Fill (Random);
      return Interfaces.Unsigned_16 (Random (1)) * 256
        + Interfaces.Unsigned_16 (Random (2));
   end Random_16;

   ---------------
   -- Random_32 --
   ---------------

   function Random_32 return Interfaces.Unsigned_32 is
   begin
      return Interfaces.Unsigned_32 (Random_16) * 65_536
        + Interfaces.Unsigned_32 (Random_16);
   end Random_32;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Connection_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Result : Net.Connections.Receive_Result;
   begin
      if Item.Id = Net.Connections.No_Connection then
         raise Constraint_Error with "net: the connection is released";
      end if;

      Connections.Receive (Now, Item.Id, Buffer, Last, Result);
      Reschedule;

      case Result is
         when Net.Connections.Data | Net.Connections.End_Of_Stream =>
            null;
         when Net.Connections.Empty =>
            Rose.Server.Block_Current_Request (Context);
         when Net.Connections.Failed =>
            raise Constraint_Error with "net: " & Failure_Text (Item.Id);
      end case;
   end Read;
   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
      Present : Boolean;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "net: unknown format";
      end if;

      Object_Id'Read (Stream, Stack_Id);
      Object_Id'Read (Stream, Restorable_Id);

      Boolean'Read (Stream, Taken_Has_Address);
      if Taken_Has_Address then
         IPv4_Address'Read (Stream, Taken_Address);
         Net.Prefix_Length'Read (Stream, Taken_Prefix);
         IPv4_Address'Read (Stream, Taken_Gateway);
      end if;

      Natural'Read (Stream, Name_Server_Total);
      for I in 1 .. Name_Server_Total loop
         IPv4_Address'Read (Stream, Name_Servers (I));
      end loop;

      DHCP.Read_State
        (Random_32'Access, Stream, With_Time_Servers => Version >= 2);

      Natural'Read (Stream, Set_Count);
      for I in 1 .. Set_Count loop
         Sets (I) := new Hosts_Object;
         IPv4_Address'Read (Stream, Sets (I).Network);
         Net.Prefix_Length'Read (Stream, Sets (I).Length);
         Boolean'Read (Stream, Sets (I).Empty);
         Object_Id'Read (Stream, Set_Ids (I));
      end loop;

      Natural'Read (Stream, Host_Count);
      for I in 1 .. Host_Count loop
         Hosts (I) := new Host_Object'(Target => Any_Address, Id => I);
         IPv4_Address'Read (Stream, Hosts (I).Target);
         Object_Id'Read (Stream, Host_Ids (I));
      end loop;

      Natural'Read (Stream, Service_Count);
      for I in 1 .. Service_Count loop
         Services (I) := new Service_Object;
         IPv4_Address'Read (Stream, Services (I).Target);
         Net.Datagrams.Port_Number'Read (Stream, Services (I).Port);
         Object_Id'Read (Stream, Service_Ids (I));
      end loop;

      Natural'Read (Stream, Local_Port_Count);
      for I in 1 .. Local_Port_Count loop
         Local_Ports (I) := new Local_Port_Object;
         Net.Connections.Port_Number'Read (Stream, Local_Ports (I).Port);
         Object_Id'Read (Stream, Local_Port_Ids (I));
      end loop;

      for Id in Endpoints'Range loop
         Boolean'Read (Stream, Present);
         if Present then
            declare
               Item : Datagram_Object renames Endpoints (Id);
            begin
               Item.Endpoint := Id;
               IPv4_Address'Read (Stream, Item.Target);
               Net.Datagrams.Port_Number'Read (Stream, Item.Port);
               Net.Datagrams.Port_Number'Read (Stream, Endpoint_Ports (Id));
               Boolean'Read (Stream, Item.Notified);
               Object_Id'Read (Stream, Endpoint_Ids (Id));
               Item.Signal := Named.Cap (Endpoint_Name (Id));
            end;
         end if;
      end loop;

      for Id in Listener_Objects'Range loop
         Boolean'Read (Stream, Present);
         if Present then
            Listener_Objects (Id).Id := Id;
            Net.Connections.Port_Number'Read
              (Stream, Listener_Objects (Id).Port);
            Object_Id'Read (Stream, Listener_Ids (Id));
         end if;
      end loop;

      for Id in Connection_Objects'Range loop
         Boolean'Read (Stream, Present);
         if Present then
            declare
               Taken : Taken_Connection renames Taken_Connections (Id);
            begin
               Connection_Objects (Id).Id := Id;
               IPv4_Address'Read (Stream, Taken.Remote);
               Net.Connections.Port_Number'Read (Stream, Taken.Remote_Port);
               Net.Connections.Port_Number'Read (Stream, Taken.Local_Port);
               Object_Id'Read (Stream, Taken.Identifier);
            end;
         end if;
      end loop;

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability
   is (Connection_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Connection.Reader_Interface));
   -------------
   -- Receive --
   -------------

   overriding procedure Receive
     (Item   : in out Datagram_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      use type Net.Datagrams.Endpoint_Id;
      Result : Net.Datagrams.Take_Result;
   begin
      if Item.Endpoint = Net.Datagrams.No_Endpoint then
         raise Constraint_Error with "net: the endpoint is released";
      end if;

      Datagrams.Take (Item.Endpoint, Buffer, Last, Result);
      case Result is
         when Net.Datagrams.Taken =>
            null;
         when Net.Datagrams.Refused =>
            raise Constraint_Error
              with "net: " & Image (Item.Target) & " port"
              & Natural'Image (Natural (Item.Port)) & " is unreachable";
         when Net.Datagrams.Empty =>
            if not Item.Notified then
               Rose.Server.Block_Current_Request (Context);
            end if;
      end case;
   end Receive;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Connection_Object) is
   begin
      if Item.Id = Net.Connections.No_Connection then
         return;
      end if;

      Connections.Close (Now, Item.Id);
      Item.Id := Net.Connections.No_Connection;
      Connection_Server.Detach (Context, Item'Unchecked_Access);
      Reschedule;
   end Release;
   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Listener_Object) is
   begin
      if Item.Id = Net.Connections.No_Listener then
         return;
      end if;

      Connections.Stop_Listening (Now, Item.Id);
      Item.Id := Net.Connections.No_Listener;
      Listener_Server.Detach (Context, Item'Unchecked_Access);
      Reschedule;
   end Release;
   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Datagram_Object) is
      use type Net.Datagrams.Endpoint_Id;
   begin
      if Item.Endpoint = Net.Datagrams.No_Endpoint then
         return;
      end if;

      Datagrams.Close (Item.Endpoint);
      if Item.Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Item.Signal);
         Item.Signal := Rose.Capabilities.Null_Capability;
      end if;
      Item.Endpoint := Net.Datagrams.No_Endpoint;
      Item.Notified := False;
      Datagram_Server.Detach (Context, Item'Unchecked_Access);
   end Release;

   --------------------
   -- Remove_Pending --
   --------------------

   procedure Remove_Pending (Index : Positive) is
   begin
      Pending (Index .. Pending_Count - 1) :=
        Pending (Index + 1 .. Pending_Count);
      Pending_Count := Pending_Count - 1;
   end Remove_Pending;

   ----------------------
   -- Remote_Hosts_Cap --
   ----------------------

   overriding function Remote_Hosts_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Stack.Remote_Hosts_Interface));

   ----------------------
   -- Remote_Hosts_Cap --
   ----------------------

   overriding function Remote_Hosts_Cap
     (Item : in out Hosts_Object)
      return Rose.Capabilities.Capability
   is (Hosts_Server.Cap_Of (Context, Item));

   -----------------
   -- Renew_Lease --
   -----------------

   overriding procedure Renew_Lease (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin
      if not DHCP.Is_Running then
         raise Constraint_Error with "net: not using DHCP";
      end if;
      DHCP.Renew (Now);
      Reschedule;
   end Renew_Lease;

   ----------------
   -- Reschedule --
   ----------------

   procedure Reschedule is
      Deadline : constant Time :=
        Time'Min (Time'Min (Link.Next_Deadline, Pinger.Next_Deadline),
                  Time'Min (DHCP.Next_Deadline,
                            Connections.Next_Deadline));
   begin
      if Link.Has_Looped then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Loop_Signal);
            Rose.System_Calls.Invoke_Capability (Params);
         end;
      end if;

      if Deadline = Time'Last or else Deadline >= Timer_Due then
         return;
      end if;

      Arm_Timer (Deadline);
   end Reschedule;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability
   is (Connection_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Connection.Resource_Interface));
   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Listener_Object)
      return Rose.Capabilities.Capability
   is (Listener_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Listener.Resource_Interface));
   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Datagram_Object)
      return Rose.Capabilities.Capability
   is (Datagram_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Datagram.Resource_Interface));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin

      --  The kernel's tick count starts again at a restore, and the
      --  timers set before it were not saved, so every deadline starts
      --  again too.

      Link.Forget_Neighbours;
      Pinger.Fail_All;
      Datagrams.Empty_Queues;
      Connections.Abort_All;
      Forget_Timer;
      Test := Off;

      --  The card's process was restored as well, and keeps the signal
      --  cap, but giving it again costs nothing.

      if Has_Card then
         Card.Notify (Card_Signal);
      end if;

      --  The lease may have ended while the system was down, or the
      --  machine moved: DHCP confirms the address (ADR 0007, section 6).

      DHCP.Restored (Now);

      Answer_Echoes;
      Answer_Connections;
      Reschedule;
   end Restored;

   --------------
   -- Restrict --
   --------------

   overriding function Restrict
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Restricted (Any_Address, 0, False, Address, Prefix_Length);
   end Restrict;

   --------------
   -- Restrict --
   --------------

   overriding function Restrict
     (Item          : in out Hosts_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
   begin
      return Restricted
        (Item.Network, Item.Length, Item.Empty, Address, Prefix_Length);
   end Restrict;

   ----------------
   -- Restricted --
   ----------------

   function Restricted
     (Network       : IPv4_Address;
      Length        : Net.Prefix_Length;
      Empty         : Boolean;
      Text          : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
      use Net.Addresses;
      Other : constant IPv4_Address := Parse (Text);
      Set   : Hosts_Access;
   begin
      if Prefix_Length > Net.Prefix_Length'Last then
         raise Constraint_Error with "net: the prefix is too long";
      end if;

      --  The addresses in both networks: the longer prefix's network if
      --  it is inside the other, and none if neither is inside the
      --  other.

      if Empty then
         Set := Set_For (Any_Address, 0, True);
      elsif Prefix_Length >= Length and then On_Link (Other, Network, Length)
      then
         Set := Set_For
           (Other and Mask (Prefix_Length), Prefix_Length, False);
      elsif Prefix_Length < Length
        and then On_Link (Network, Other, Prefix_Length)
      then
         Set := Set_For (Network and Mask (Length), Length, False);
      else
         Set := Set_For (Any_Address, 0, True);
      end if;

      return Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
        (Hosts_Server.Cap_Of (Context, Set.all));
   end Restricted;

   ----------
   -- Send --
   ----------

   overriding procedure Send
     (Item   : in out Datagram_Object;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
      use type Net.Datagrams.Endpoint_Id;
      Result : Net.Links.Send_Result;
   begin
      if Item.Endpoint = Net.Datagrams.No_Endpoint then
         raise Constraint_Error with "net: the endpoint is released";
      end if;

      Datagrams.Send (Now, Item.Endpoint, Buffer, Result);
      Reschedule;

      case Result is
         when Net.Links.Sent | Net.Links.Held =>
            null;
         when Net.Links.Too_Long =>
            raise Constraint_Error with "net: the datagram is too long";
         when others =>
            raise Constraint_Error
              with "net: cannot send to " & Image (Item.Target);
      end case;
   end Send;

   ----------------
   -- Send_Frame --
   ----------------

   overriding procedure Send_Frame
     (Device : in out Card_Device;
      Frame  : Octets)
   is
      pragma Unreferenced (Device);
   begin
      Card.Send_Frame (Frame);
   exception
      when others =>
         null;
   end Send_Frame;

   -----------------
   -- Service_Cap --
   -----------------

   overriding function Service_Cap
     (Item : in out Service_Object)
      return Rose.Capabilities.Capability
   is (Service_Server.Cap_Of (Context, Item));

   -----------------
   -- Service_For --
   -----------------

   function Service_For
     (Target : IPv4_Address;
      Port   : Net.Datagrams.Port_Number)
      return Service_Access
   is
   begin
      for I in 1 .. Service_Count loop
         if Services (I).Target = Target and then Services (I).Port = Port
         then
            return Services (I);
         end if;
      end loop;

      if Service_Count = Max_Services then
         raise Constraint_Error with "net: too many services";
      end if;

      Service_Count := Service_Count + 1;
      Services (Service_Count) :=
        new Service_Object'(Target => Target, Port => Port);
      Service_Server.Attach (Context, Services (Service_Count));
      return Services (Service_Count);
   end Service_For;

   -------------
   -- Set_For --
   -------------

   function Set_For
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean)
      return Hosts_Access
   is
   begin
      for I in 1 .. Set_Count loop
         if Sets (I).Empty = Empty
           and then (Empty
                     or else (Sets (I).Network = Network
                              and then Sets (I).Length = Length))
         then
            return Sets (I);
         end if;
      end loop;

      if Set_Count = Max_Sets then
         raise Constraint_Error with "net: too many host sets";
      end if;

      Set_Count := Set_Count + 1;
      Sets (Set_Count) :=
        new Hosts_Object'
          (Network => Network, Length => Length, Empty => Empty);
      Hosts_Server.Attach (Context, Sets (Set_Count));
      return Sets (Set_Count);
   end Set_For;

   ----------------
   -- Set_Static --
   ----------------

   overriding procedure Set_Static
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural;
      Gateway       : String)
   is
      pragma Unreferenced (Item);
      Own    : constant IPv4_Address := Parse (Address);
      Router : constant IPv4_Address :=
        (if Gateway = "" then Any_Address else Parse (Gateway));
   begin
      if Own = Any_Address then
         raise Constraint_Error with "net: 0.0.0.0 is not an address";
      elsif Prefix_Length > Net.Prefix_Length'Last then
         raise Constraint_Error with "net: the prefix is too long";
      end if;

      DHCP.Stop;
      Name_Server_Total := 0;
      Link.Set_Address (Own, Prefix_Length, Router);
      Reschedule;
   end Set_Static;

   ---------------
   -- Stack_Cap --
   ---------------

   overriding function Stack_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of (Context, Item));

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------
   -- Start_Test --
   ----------------

   procedure Start_Test is
   begin
      Test := Waiting_Address;
      Check_Test;
   end Start_Test;

   ----------------
   -- Status_Cap --
   ----------------

   overriding function Status_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Status_Interface));

   ----------------
   -- Stream_Cap --
   ----------------

   overriding function Stream_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability
   is (Connection_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Connection.Stream_Interface));
   ---------------
   -- Take_Over --
   ---------------

   procedure Take_Over is
      use type Net.Datagrams.Endpoint_Id;
   begin
      if Taken_Has_Address then
         Link.Set_Address (Taken_Address, Taken_Prefix, Taken_Gateway);
      end if;

      for I in 1 .. Set_Count loop
         Hosts_Server.Attach (Context, Sets (I), Set_Ids (I));
      end loop;

      for I in 1 .. Host_Count loop
         Host_Server.Attach (Context, Hosts (I), Host_Ids (I));
      end loop;

      for I in 1 .. Service_Count loop
         Service_Server.Attach (Context, Services (I), Service_Ids (I));
      end loop;

      for I in 1 .. Local_Port_Count loop
         Local_Port_Server.Attach
           (Context, Local_Ports (I), Local_Port_Ids (I));
      end loop;

      --  The endpoints keep their ports, so that their holders' Sends go
      --  on from the same place, but nothing that was queued on them.

      for Id in Endpoints'Range loop
         if Endpoints (Id).Endpoint /= Net.Datagrams.No_Endpoint then
            Datagrams.Reopen
              (Id, Endpoints (Id).Target, Endpoints (Id).Port,
               Endpoint_Ports (Id));
            Datagram_Server.Attach
              (Context, Endpoints (Id)'Access, Endpoint_Ids (Id));
         end if;
      end loop;

      for Id in Listener_Objects'Range loop
         if Listener_Objects (Id).Id /= Net.Connections.No_Listener then
            Connections.Listen_At (Id, Listener_Objects (Id).Port);
            Listener_Server.Attach
              (Context, Listener_Objects (Id)'Access, Listener_Ids (Id));
         end if;
      end loop;

      --  The connections are reset, as at a restore (ADR 0007, sections 6
      --  and 8), and keep their objects until their holders release them:
      --  their held calls fail at the first signal, which
      --  Answer_Connections answers.

      for Id in Connection_Objects'Range loop
         if Connection_Objects (Id).Id /= Net.Connections.No_Connection then
            declare
               Taken : Taken_Connection renames Taken_Connections (Id);
            begin
               Connections.Add_Aborted
                 (Id, Taken.Remote, Taken.Remote_Port, Taken.Local_Port);
               Connection_Server.Attach
                 (Context, Connection_Objects (Id)'Access, Taken.Identifier);
            end;
         end if;
      end loop;

      --  The calls that moved here are held again only when this version
      --  serves, so a timer's signal starts the echoes and connections
      --  again, and fails the held calls of the connections.

      Arm_Timer (Now);
      Start_Again := True;
   end Take_Over;

   -----------------
   -- Time_Server --
   -----------------

   overriding function Time_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Index > DHCP.Time_Server_Count then
         raise Constraint_Error with "net: no such time server";
      end if;
      return Image (DHCP.Time_Server (Index));
   end Time_Server;

   -----------------------
   -- Time_Server_Count --
   -----------------------

   overriding function Time_Server_Count
     (Item : in out Stack_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return DHCP.Time_Server_Count;
   end Time_Server_Count;

   --------------
   -- Use_Dhcp --
   --------------

   overriding procedure Use_Dhcp (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin
      if not Has_Card then
         raise Constraint_Error with "net: no card";
      end if;
      Name_Server_Total := 0;
      DHCP.Start (Now, Random_32'Access);
      Reschedule;
   end Use_Dhcp;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Connection_Object;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
      Result : Net.Connections.Send_Result;
   begin
      if Item.Id = Net.Connections.No_Connection then
         raise Constraint_Error with "net: the connection is released";
      end if;

      Connections.Send (Now, Item.Id, Buffer, Result);
      Reschedule;

      case Result is
         when Net.Connections.Accepted =>
            null;
         when Net.Connections.Full =>
            Rose.Server.Block_Current_Request (Context);
         when Net.Connections.Too_Long =>
            raise Constraint_Error with "net: the write is too long";
         when Net.Connections.Failed =>
            raise Constraint_Error with "net: " & Failure_Text (Item.Id);
      end case;
   end Write;
   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Net.Datagrams.Endpoint_Id;
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Object_Id'Write
        (Stream, Stack_Server.Identifier_Of (Context, The_Stack'Access));
      Object_Id'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Context, The_Stack'Access));

      Boolean'Write (Stream, Link.Has_Address);
      if Link.Has_Address then
         IPv4_Address'Write (Stream, Link.Address);
         Net.Prefix_Length'Write (Stream, Link.Prefix);
         IPv4_Address'Write (Stream, Link.Gateway);
      end if;

      Natural'Write (Stream, Name_Server_Total);
      for I in 1 .. Name_Server_Total loop
         IPv4_Address'Write (Stream, Name_Servers (I));
      end loop;

      DHCP.Write_State (Stream);

      Natural'Write (Stream, Set_Count);
      for I in 1 .. Set_Count loop
         IPv4_Address'Write (Stream, Sets (I).Network);
         Net.Prefix_Length'Write (Stream, Sets (I).Length);
         Boolean'Write (Stream, Sets (I).Empty);
         Object_Id'Write
           (Stream, Hosts_Server.Identifier_Of (Context, Sets (I)));
      end loop;

      Natural'Write (Stream, Host_Count);
      for I in 1 .. Host_Count loop
         IPv4_Address'Write (Stream, Hosts (I).Target);
         Object_Id'Write
           (Stream, Host_Server.Identifier_Of (Context, Hosts (I)));
      end loop;

      Natural'Write (Stream, Service_Count);
      for I in 1 .. Service_Count loop
         IPv4_Address'Write (Stream, Services (I).Target);
         Net.Datagrams.Port_Number'Write (Stream, Services (I).Port);
         Object_Id'Write
           (Stream, Service_Server.Identifier_Of (Context, Services (I)));
      end loop;

      Natural'Write (Stream, Local_Port_Count);
      for I in 1 .. Local_Port_Count loop
         Net.Connections.Port_Number'Write (Stream, Local_Ports (I).Port);
         Object_Id'Write
           (Stream,
            Local_Port_Server.Identifier_Of (Context, Local_Ports (I)));
      end loop;

      for Id in Endpoints'Range loop
         declare
            Item : Datagram_Object renames Endpoints (Id);
            Open : constant Boolean :=
              Item.Endpoint /= Net.Datagrams.No_Endpoint;
         begin
            Boolean'Write (Stream, Open);
            if Open then
               IPv4_Address'Write (Stream, Item.Target);
               Net.Datagrams.Port_Number'Write (Stream, Item.Port);
               Net.Datagrams.Port_Number'Write
                 (Stream, Datagrams.Local_Port (Id));
               Boolean'Write (Stream, Item.Notified);
               Object_Id'Write
                 (Stream,
                  Datagram_Server.Identifier_Of (Context, Item'Access));
               if Item.Signal /= Rose.Capabilities.Null_Capability then
                  Named.Add (Endpoint_Name (Id), Item.Signal);
               end if;
            end if;
         end;
      end loop;

      for Id in Listener_Objects'Range loop
         declare
            Item : Listener_Object renames Listener_Objects (Id);
            Open : constant Boolean := Item.Id = Id;
         begin
            Boolean'Write (Stream, Open);
            if Open then
               Net.Connections.Port_Number'Write (Stream, Item.Port);
               Object_Id'Write
                 (Stream,
                  Listener_Server.Identifier_Of (Context, Item'Access));
            end if;
         end;
      end loop;

      for Id in Connection_Objects'Range loop
         declare
            Item : Connection_Object renames Connection_Objects (Id);
            Open : constant Boolean := Item.Id = Id;
         begin
            Boolean'Write (Stream, Open);
            if Open then
               IPv4_Address'Write
                 (Stream, Net.Connections.Remote (Connections, Id));
               Net.Connections.Port_Number'Write
                 (Stream, Net.Connections.Remote_Port (Connections, Id));
               Net.Connections.Port_Number'Write
                 (Stream, Net.Connections.Local_Port (Connections, Id));
               Object_Id'Write
                 (Stream,
                  Connection_Server.Identifier_Of (Context, Item'Access));
            end if;
         end;
      end loop;
   end Write_State;

   ----------------
   -- Writer_Cap --
   ----------------

   overriding function Writer_Cap
     (Item : in out Connection_Object)
      return Rose.Capabilities.Capability
   is (Connection_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Connection.Writer_Interface));

end Net.Server;
