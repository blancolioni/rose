with Ada.Streams;
with Interfaces;

with Net.Datagrams;
with Net.DHCP;
with Net.Links;

package Net.DHCP_Clients is

   pragma Preelaborate;

   --  The DHCP client of a link (RFC 2131, #299). It takes the
   --  datagrams to port 68 from Net.Datagrams, and sends its own,
   --  through the link, as broadcasts until it has an address. When it
   --  is bound, it gives the link the lease's address, prefix and
   --  gateway, and keeps the lease's name servers.
   --
   --  Like the link, it is given the time, and does nothing by itself.

   type State is
     (Stopped,      --  Not running: the address is set by hand, or none.
      Selecting,    --  DISCOVER sent, waiting for an offer.
      Requesting,   --  REQUEST sent for an offer, waiting for its ACK.
      Rebooting,    --  REQUEST sent for the address the link has, after
                    --  a restore (INIT-REBOOT), waiting for its ACK.
      Bound,        --  The lease holds, until its renewal time.
      Renewing,     --  REQUEST sent to the lease's server.
      Rebinding);   --  REQUEST broadcast to any server.

   First_Retry : constant := 4_000;
   Last_Retry  : constant := 64_000;
   --  A DISCOVER or a REQUEST that has no answer is sent again, after
   --  4, 8, 16, 32 and then 64 seconds (RFC 2131, 4.1).

   Max_Requests : constant := 4;
   --  The REQUESTs sent for an offer, or after a restore, before the
   --  client starts again with a DISCOVER.

   Min_Renewal_Retry : constant := 60_000;
   --  While it renews or rebinds, the client sends again after half the
   --  time left to the next stage, but no sooner than this (RFC 2131,
   --  4.4.5).

   Default_Lease : constant := 3_600;
   --  The seconds of a lease whose ACK gives none.

   type Random_Function is access function return Interfaces.Unsigned_32;

   type Client (Link : not null access Net.Links.Link'Class) is
     limited new Net.Datagrams.Port_Receiver with private;

   overriding procedure Receive_Datagram
     (Item        : in out Client;
      Now         : Time;
      Source      : IPv4_Address;
      Source_Port : Net.Datagrams.Port_Number;
      Payload     : Octets);
   --  A datagram to port 68: an offer, an ACK or a NAK, if it is for the
   --  client's transaction and card.

   procedure Start
     (Item   : in out Client;
      Now    : Time;
      Random : not null Random_Function);
   --  Forget any lease, clear the link's address, and send a DISCOVER.
   --  Each transaction's identifier comes from Random, which should be
   --  hard to guess.

   procedure Stop (Item : in out Client);
   --  Stop, and forget the lease and its name servers, but leave the
   --  link's address, which its owner sets by hand.

   procedure Renew
     (Item : in out Client;
      Now  : Time)
     with Pre => Is_Running (Item);
   --  Ask the lease's server to renew it now, or Start again if there is
   --  no lease.

   procedure Restored
     (Item : in out Client;
      Now  : Time);
   --  The system was down for a time that the client can't know, and the
   --  kernel's tick count started again. Ask to keep the address that the
   --  link has (INIT-REBOOT), or Start again if there is none.

   procedure Write_State
     (Item   : Client;
      Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  The client's state, for a new version of net (#1262): where it
   --  is, its lease, its deadlines, and the name and time servers that
   --  the lease gave. Its deadlines are the kernel's time, which goes on
   --  in the same boot.

   procedure Read_State
     (Item              : in out Client;
      Random            : not null Random_Function;
      Stream            : not null access
        Ada.Streams.Root_Stream_Type'Class;
      With_Time_Servers : Boolean := True);
   --  The state that the old version wrote, with Random for the
   --  transaction ids from now on. The client carries on from there, and
   --  sends nothing until its next deadline or message. A version that
   --  came before the time servers (#1882) didn't write them: then
   --  With_Time_Servers is False, and there are none until the next ACK.

   function Next_Deadline (Item : Client) return Time;

   procedure Tick
     (Item : in out Client;
      Now  : Time);
   --  Send again, or move to the next stage, as the time says. A lease
   --  that expires clears the link's address, and the client starts
   --  again.

   function Current_State (Item : Client) return State;

   function Is_Running (Item : Client) return Boolean
   is (Current_State (Item) /= Stopped);

   function Name_Server_Count (Item : Client) return Natural;

   function Name_Server
     (Item  : Client;
      Index : Positive)
      return IPv4_Address
     with Pre => Index <= Name_Server_Count (Item);

   function Time_Server_Count (Item : Client) return Natural;
   --  The NTP servers that the lease gave (option 42), replaced at each
   --  ACK, as the name servers are.

   function Time_Server
     (Item  : Client;
      Index : Positive)
      return IPv4_Address
     with Pre => Index <= Time_Server_Count (Item);

   function Server (Item : Client) return IPv4_Address;
   --  The lease's server, or 0.

   type Counter is mod 2 ** 32;

   type Statistics is
      record
         Sent      : Counter := 0;
         Leases    : Counter := 0;
         --  ACKs that bound or renewed a lease.
         Naks      : Counter := 0;
         Expired   : Counter := 0;
         Ignored   : Counter := 0;
         --  Replies that didn't parse, or were for another transaction,
         --  another card, or another stage.
      end record;

   function Counts (Item : Client) return Statistics;

private

   type Client (Link : not null access Net.Links.Link'Class) is
     limited new Net.Datagrams.Port_Receiver with
      record
         Current      : State := Stopped;
         Random       : Random_Function := null;
         Xid          : Interfaces.Unsigned_32 := 0;
         Deadline     : Time := Time'Last;
         --  When to send again, or to move on.
         Wait         : Time := First_Retry;
         --  The time before the next retry of a DISCOVER or a REQUEST.
         Requests     : Natural := 0;
         Offered      : IPv4_Address := Any_Address;
         Offer_Server : IPv4_Address := Any_Address;
         Lease_Server : IPv4_Address := Any_Address;
         Renew_At     : Time := Time'Last;
         Rebind_At    : Time := Time'Last;
         Expire_At    : Time := Time'Last;
         Name_Servers : Net.DHCP.Address_Array := (others => Any_Address);
         Name_Count   : Natural := 0;
         Time_Servers : Net.DHCP.Address_Array := (others => Any_Address);
         Time_Count   : Natural := 0;
         Stats        : Statistics;
      end record;

end Net.DHCP_Clients;
