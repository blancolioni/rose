with Interfaces;

with Net.Links;
with Net.UDP;

package Net.Datagrams is

   pragma Preelaborate;

   use type Interfaces.Unsigned_16;

   --  UDP on a link (#298). An Endpoints is the link's receiver for
   --  protocol 17, and keeps the datagram endpoints that its owner opens.
   --  Each endpoint is connected (ADR 0007, section 3): it sends to one
   --  remote address and port, from a local port of its own, and takes
   --  only datagrams from there.
   --
   --  Received datagrams wait in a pool of buffers shared by every
   --  endpoint, each of which may hold Max_Queued of them. A datagram
   --  that finds its endpoint's queue full, or the pool empty, is
   --  dropped, as on the wire.
   --
   --  Like the link, it is given the time, and does nothing by itself.

   Max_Endpoints : constant := 32;
   Pool_Size     : constant := 32;
   Max_Queued    : constant := 8;

   Max_Payload_Size : constant :=
     Net.Links.Max_Payload_Size - Net.UDP.Header_Size;
   --  1472 bytes: packets aren't fragmented, so a datagram fits in one
   --  frame.

   First_Ephemeral : constant := 49_152;
   Last_Ephemeral  : constant := 65_535;
   --  The local ports that endpoints are given (RFC 6335).

   subtype Port_Number is Net.UDP.Port_Number;

   type Endpoint_Id is range 0 .. Max_Endpoints;
   No_Endpoint : constant Endpoint_Id := 0;
   subtype Valid_Endpoint_Id is Endpoint_Id range 1 .. Max_Endpoints;

   type Port_Receiver is limited interface;
   --  What takes the datagrams to one local port from anyone, such as
   --  the DHCP client (#299), rather than an endpoint.

   procedure Receive_Datagram
     (Item        : in out Port_Receiver;
      Now         : Time;
      Source      : IPv4_Address;
      Source_Port : Port_Number;
      Payload     : Octets)
   is abstract;
   --  A datagram to its port has arrived, for this host or a broadcast.

   type Port_Receiver_Access is access all Port_Receiver'Class;

   type Endpoints (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with private;

   overriding procedure Receive
     (Item        : in out Endpoints;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets);

   overriding procedure Unreachable
     (Item        : in out Endpoints;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets);
   --  The link gave up on the next hop of a datagram, or an ICMP
   --  destination unreachable quotes one: its endpoint is refused.

   procedure Start (Item : in out Endpoints);
   --  Become the link's receiver for UDP.

   procedure Set_Port_Receiver
     (Item   : in out Endpoints;
      Port   : Port_Number;
      Target : Port_Receiver_Access)
     with Pre => Port < First_Ephemeral;
   --  Give the datagrams to Port to Target, whoever sends them, and
   --  whether they are for this host or a broadcast. One port can have
   --  a receiver: a later call replaces it, and a null Target removes
   --  it.

   procedure Open
     (Item        : in out Endpoints;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Random      : Interfaces.Unsigned_16;
      Endpoint    : out Endpoint_Id)
     with Pre => Remote_Port /= 0;
   --  A new endpoint for Remote and Remote_Port, with an ephemeral local
   --  port that no other endpoint has. The search for a free port starts
   --  at a point that Random chooses, which should be hard to guess
   --  (ADR 0007, section 9). Endpoint is No_Endpoint if there are
   --  Max_Endpoints already.

   procedure Reopen
     (Item        : in out Endpoints;
      Endpoint    : Valid_Endpoint_Id;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
     with Pre => not Is_Open (Item, Endpoint) and then Remote_Port /= 0;
   --  Open Endpoint for Remote and Remote_Port, from Local_Port: a new
   --  version of net takes over the endpoints that the old one had open,
   --  with their indices and ports (#1262). Nothing is queued on it.

   procedure Close
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id);
   --  Forget Endpoint and its queue, and free its local port.

   function Is_Open
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Boolean;

   function Local_Port
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Port_Number
     with Pre => Is_Open (Item, Endpoint);

   procedure Send
     (Item     : in out Endpoints;
      Now      : Time;
      Endpoint : Valid_Endpoint_Id;
      Payload  : Octets;
      Result   : out Net.Links.Send_Result)
     with Pre => Is_Open (Item, Endpoint);
   --  Send Payload as one datagram to Endpoint's remote address and
   --  port. Result is Too_Long, and nothing is sent, if it is more than
   --  Max_Payload_Size bytes; otherwise it is the link's.

   type Take_Result is
     (Taken,     --  The oldest datagram, cut short if Buffer is.
      Empty,     --  Nothing is queued.
      Refused);  --  The remote end is unreachable (Unreachable).

   procedure Take
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id;
      Buffer   : out Octets;
      Last     : out Index;
      Result   : out Take_Result)
     with Pre => Is_Open (Item, Endpoint);
   --  Take Endpoint's oldest datagram into Buffer, up to Last. A refusal
   --  is reported once, before the datagrams that are queued, and Last
   --  is Buffer'First - 1 unless a datagram is Taken.

   function Is_Ready
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Boolean
     with Pre => Is_Open (Item, Endpoint);
   --  Whether Take would give something other than Empty.

   procedure Take_Arrived
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id;
      Arrived  : out Boolean);
   --  Whether a datagram or a refusal has come for Endpoint since this
   --  was last asked: its owner then signals the endpoint's holder, and
   --  answers a Receive that waits.

   function Has_Arrived (Item : Endpoints) return Boolean;
   --  Whether anything has arrived for any endpoint since Clear_Arrived:
   --  its owner then asks Take_Arrived of each.

   procedure Clear_Arrived (Item : in out Endpoints);

   procedure Empty_Queues (Item : in out Endpoints);
   --  Drop every queued datagram and refusal, and keep the endpoints, as
   --  at a restore (ADR 0007, section 6).

   type Counter is mod 2 ** 32;

   type Statistics is
      record
         Received     : Counter := 0;
         --  Datagrams queued for an endpoint.
         Malformed    : Counter := 0;
         Unmatched    : Counter := 0;
         --  Datagrams that match no endpoint: another port, or another
         --  sender.
         Dropped      : Counter := 0;
         --  Datagrams for an endpoint whose queue, or the pool, was full.
         Refusals     : Counter := 0;
      end record;

   function Counts (Item : Endpoints) return Statistics;

private

   subtype Buffer_Index is Index range 1 .. Max_Payload_Size;

   type Slot is
      record
         Owner : Endpoint_Id := No_Endpoint;
         Order : Interfaces.Unsigned_32 := 0;
         Size  : Index := 0;
         Data  : Octets (Buffer_Index) := (others => 0);
      end record;

   type Slot_Array is array (1 .. Pool_Size) of Slot;

   type Endpoint is
      record
         Open        : Boolean := False;
         Remote      : IPv4_Address := Any_Address;
         Remote_Port : Port_Number := 0;
         Local_Port  : Port_Number := 0;
         Queued      : Natural := 0;
         Refused     : Boolean := False;
         Arrived     : Boolean := False;
      end record;

   type Endpoint_Array is array (Valid_Endpoint_Id) of Endpoint;

   type Endpoints (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with
      record
         Table      : Endpoint_Array;
         Pool       : Slot_Array;
         Next_Order : Interfaces.Unsigned_32 := 0;
         Arrived    : Boolean := False;
         Port       : Port_Number := 0;
         Port_Target : Port_Receiver_Access := null;
         Stats      : Statistics;
      end record;

end Net.Datagrams;
