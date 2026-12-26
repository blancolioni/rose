with Interfaces;

package Net.DHCP is

   pragma Pure;

   --  DHCP messages (RFC 2131, with the options of RFC 2132): the client
   --  side, which sends DISCOVER and REQUEST and reads OFFER, ACK and NAK
   --  (#299). Ironclad's networking-dhcp was the reference for the
   --  layout; no code is copied from it.

   Client_Port : constant := 68;
   Server_Port : constant := 67;

   Header_Size  : constant := 240;
   --  The BOOTP fields, 236 bytes, and the magic cookie.
   Message_Size : constant := 300;
   --  What Put_Request writes: the BOOTP minimum, which some relays
   --  require, with room for the client's options.

   Max_Name_Servers : constant := 4;

   Max_Time_Servers : constant := Max_Name_Servers;
   --  NTP servers (option 42): ntp asks up to four a round (ADR 0072,
   --  section 5). Name and time servers share Address_Array.

   type Message_Kind is
     (None, Discover, Offer, Request, Decline, Ack, Nak, Release, Inform);
   --  Option 53's values, 1 to 8, or None if the option is missing.

   type Address_Array is array (1 .. Max_Name_Servers) of IPv4_Address;

   Infinite : constant Interfaces.Unsigned_32 := 16#FFFF_FFFF#;
   --  A lease time that never ends.

   type Message is
      record
         Xid               : Interfaces.Unsigned_32 := 0;
         Your_Address      : IPv4_Address := Any_Address;
         Client_MAC        : MAC_Address := 0;
         Kind              : Message_Kind := None;
         Server_Id         : IPv4_Address := Any_Address;
         Lease_Time        : Interfaces.Unsigned_32 := 0;
         Renewal_Time      : Interfaces.Unsigned_32 := 0;
         Rebinding_Time    : Interfaces.Unsigned_32 := 0;
         --  In seconds, or 0 if the option is missing.
         Has_Mask          : Boolean := False;
         Mask              : IPv4_Address := 0;
         Router            : IPv4_Address := Any_Address;
         --  The first router, or 0.
         Name_Server_Count : Natural := 0;
         Name_Servers      : Address_Array := (others => Any_Address);
         Time_Server_Count : Natural := 0;
         Time_Servers      : Address_Array := (others => Any_Address);
      end record;

   procedure Parse
     (Data  : Octets;
      Item  : out Message;
      Valid : out Boolean);
   --  Read a server's reply, all of Data, a datagram's payload. Valid is
   --  False unless it is a BOOTREPLY for Ethernet with the magic cookie,
   --  its options fit in Data and have the lengths that RFC 2132 gives,
   --  and it has a message type. Options that net doesn't use are
   --  skipped, and name servers past Max_Name_Servers and time servers
   --  past Max_Time_Servers are ignored.

   procedure Put_Request
     (Data           : in out Octets;
      Kind           : Message_Kind;
      Xid            : Interfaces.Unsigned_32;
      MAC            : MAC_Address;
      Client_Address : IPv4_Address;
      Requested      : IPv4_Address;
      Server_Id      : IPv4_Address)
     with Pre => Data'Length = Message_Size
                 and then Kind in Discover | Request;
   --  Write a DISCOVER or a REQUEST from the card MAC as all of Data.
   --  Client_Address is "ciaddr", the address the client has while it
   --  renews or rebinds, or 0; with 0 the broadcast flag is set, so that
   --  the server answers a client with no address by broadcast. The
   --  requested address (option 50) and the server identifier (option
   --  54) are written unless they are 0. The parameter request list asks
   --  for the mask, the router, the name servers, the time servers and
   --  the times.

end Net.DHCP;
