with Interfaces;

package Net.ARP is

   pragma Pure;

   --  ARP packets for IPv4 over Ethernet (RFC 826): the only kind net
   --  sends or reads.

   Packet_Size : constant := 28;

   Request : constant := 1;
   Reply   : constant := 2;

   type Packet is
      record
         Operation  : Interfaces.Unsigned_16 := Request;
         Sender_MAC : MAC_Address := 0;
         Sender_IP  : IPv4_Address := 0;
         Target_MAC : MAC_Address := 0;
         Target_IP  : IPv4_Address := 0;
      end record;

   procedure Parse
     (Data  : Octets;
      Item  : out Packet;
      Valid : out Boolean);
   --  Read the packet at the start of Data, an Ethernet frame's payload.
   --  Valid is False if Data is too short, if the packet isn't for
   --  Ethernet and IPv4 (hardware type 1, protocol type 16#0800#, address
   --  lengths 6 and 4), or if its operation is neither Request nor Reply.

   procedure Put
     (Data : in out Octets;
      Item : Packet)
     with Pre => Data'Length >= Packet_Size;
   --  Write Item, for Ethernet and IPv4, at the start of Data.

end Net.ARP;
