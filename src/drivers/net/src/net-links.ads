with Interfaces;

with Net.Ethernet;
with Net.IPv4;

package Net.Links is

   pragma Preelaborate;

   --  One Ethernet link and the IPv4 address on it: ARP, and sending and
   --  receiving IPv4 packets (#296). The link does nothing by itself.
   --  Its owner gives it each frame that arrives (Receive_Frame), and
   --  the time when its next deadline passes (Tick), and the link sends
   --  frames through its Device. Every operation takes the time, so that
   --  the link needs no clock, and the tests can set it.

   type Frame_Device is limited interface;

   procedure Send_Frame
     (Device : in out Frame_Device;
      Frame  : Octets)
   is abstract;
   --  Send one Ethernet frame. A frame that can't be sent is lost, as on
   --  the wire.

   type Receiver is limited interface;
   --  What a protocol above IPv4 (ICMP, UDP or TCP) is given.

   procedure Receive
     (Item        : in out Receiver;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets)
   is abstract;
   --  A packet for this protocol has arrived for this host.

   procedure Unreachable
     (Item        : in out Receiver;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets)
   is abstract;
   --  A packet for this protocol, which Send held while it asked for the
   --  next hop's Ethernet address, was dropped, because nothing answered.

   type Receiver_Access is access all Receiver'Class;

   Table_Size     : constant := 32;
   --  The neighbours that the link remembers.
   Max_Requests   : constant := 3;
   Request_Period : constant := 1_000;
   --  ARP requests for a neighbour, and the milliseconds between them.
   Reachable_Time : constant := 600_000;
   --  How long a neighbour's answer is kept, in milliseconds.

   Max_Payload_Size : constant :=
     Ethernet.Max_Payload_Size - IPv4.Min_Header_Size;
   --  Packets are never fragmented.

   type Link (Device : not null access Frame_Device'Class) is
     tagged limited private;

   procedure Start
     (Item : in out Link;
      MAC  : MAC_Address);
   --  Use MAC, the card's address, as the link's own.

   function MAC (Item : Link) return MAC_Address;

   procedure Set_Address
     (Item    : in out Link;
      Address : IPv4_Address;
      Length  : Prefix_Length;
      Gateway : IPv4_Address)
     with Pre => Address /= Any_Address;
   --  Use Address on a network with prefix Length, and send packets for
   --  other networks through Gateway, or nowhere if Gateway is 0. The
   --  neighbours that the link knew are forgotten.

   procedure Clear_Address (Item : in out Link);
   --  Have no address: send only broadcasts, from 0.0.0.0, and accept
   --  only broadcasts, as DHCP does before it has a lease.

   function Has_Address (Item : Link) return Boolean;
   function Address (Item : Link) return IPv4_Address;
   function Prefix (Item : Link) return Prefix_Length;
   function Gateway (Item : Link) return IPv4_Address;

   procedure Set_Receiver
     (Item     : in out Link;
      Protocol : Octet;
      Target   : Receiver_Access);
   --  Give packets for Protocol to Target, or drop them if it is null.

   type Send_Result is
     (Sent,        --  The frame has gone to the device.
      Held,        --  Held while ARP asks for the next hop's address.
      No_Address,  --  The link has no address, and this isn't a broadcast.
      No_Route,    --  Another network, and no gateway.
      Busy,        --  The next hop has a packet held already, or the
                   --  table is full of neighbours being asked for.
      Too_Long);   --  More than Max_Payload_Size bytes.

   procedure Send
     (Item        : in out Link;
      Now         : Time;
      Destination : IPv4_Address;
      Protocol    : Octet;
      Payload     : Octets;
      Result      : out Send_Result);
   --  Send Payload to Destination in an IPv4 packet. A packet for a next
   --  hop whose address isn't known yet is held, one for each next hop,
   --  and sent when ARP answers, or given to Protocol's receiver as
   --  Unreachable if it never does.

   procedure Probe
     (Item    : in out Link;
      Now     : Time;
      Address : IPv4_Address);
   --  Ask for Address's Ethernet address, as Send would, but with no
   --  packet to hold, unless it is known or being asked for already.

   procedure Receive_Frame
     (Item  : in out Link;
      Now   : Time;
      Frame : Octets);
   --  Handle a frame from the device: answer ARP, learn from it, and
   --  give IPv4 packets for this host to their protocol's receiver.

   procedure Report_Unreachable
     (Item        : in out Link;
      Now         : Time;
      Protocol    : Octet;
      Destination : IPv4_Address;
      Payload     : Octets);
   --  Tell Protocol's receiver, if it has one, that a packet it sent to
   --  Destination was unreachable. Payload is what is known of that
   --  packet's payload, such as the 8 bytes that an ICMP error quotes.

   function Next_Deadline (Item : Link) return Time;
   --  When Tick next has something to do, or Time'Last if never.

   procedure Tick
     (Item : in out Link;
      Now  : Time);
   --  Ask again for neighbours that haven't answered, give up on those
   --  that have been asked Max_Requests times, and forget answers older
   --  than Reachable_Time.

   procedure Add_Static
     (Item    : in out Link;
      Address : IPv4_Address;
      MAC     : MAC_Address);
   --  Know Address's Ethernet address for good. Nothing is done if the
   --  table is full of static entries.

   procedure Forget_Neighbours (Item : in out Link);
   --  Forget every neighbour that isn't static, and drop the packets held
   --  for them, without telling their receivers. A restore does this,
   --  since the hosts on the link may have changed (ADR 0007, section 6).

   procedure Lookup
     (Item    : Link;
      Address : IPv4_Address;
      MAC     : out MAC_Address;
      Found   : out Boolean);
   --  The Ethernet address known for Address, if one is.

   type Counter is mod 2 ** 32;

   type Statistics is
      record
         Frames_Received : Counter := 0;
         Frames_Sent     : Counter := 0;
         Malformed       : Counter := 0;
         --  Frames, ARP packets and IPv4 packets that didn't parse.
         Not_For_Us      : Counter := 0;
         --  Frames for another card, and packets for another host.
         Fragments       : Counter := 0;
         Unknown_Type    : Counter := 0;
         --  Frames that are neither ARP nor IPv4.
         No_Receiver     : Counter := 0;
         --  Packets for a protocol with no receiver.
         Unanswered      : Counter := 0;
         --  Neighbours that never answered.
      end record;

   function Counts (Item : Link) return Statistics;

private

   type Entry_State is (Free, Asking, Reachable, Static);

   subtype Held_Index is Index range 1 .. Ethernet.Max_Payload_Size;

   type Neighbour is
      record
         State     : Entry_State := Free;
         Address   : IPv4_Address := 0;
         MAC       : MAC_Address := 0;
         Deadline  : Time := 0;
         --  Asking: when to ask again. Reachable: when to forget it.
         Requests  : Natural := 0;
         Held_Size : Index := 0;
         Held      : Octets (Held_Index) := (others => 0);
         --  An IPv4 packet waiting for the answer, with its header.
      end record;

   type Neighbour_Array is array (1 .. Table_Size) of Neighbour;

   type Receiver_Array is array (Octet) of Receiver_Access;

   type Link (Device : not null access Frame_Device'Class) is
     tagged limited record
      Own_MAC     : MAC_Address := 0;
      Configured  : Boolean := False;
      Own_Address : IPv4_Address := 0;
      Length      : Prefix_Length := 0;
      Router      : IPv4_Address := 0;
      Next_Id     : Interfaces.Unsigned_16 := 0;
      Table       : Neighbour_Array;
      Receivers   : Receiver_Array := (others => null);
      Stats       : Statistics;
   end record;

end Net.Links;
