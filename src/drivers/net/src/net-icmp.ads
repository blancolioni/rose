with Interfaces;

package Net.ICMP is

   pragma Pure;

   --  ICMP messages (RFC 792): echo request and reply, and the errors
   --  that quote a packet, of which net reads destination unreachable.
   --  Ironclad has no ICMP, so this is new code (#297).

   Header_Size : constant := 8;
   --  The type, the code, the checksum, and four bytes that depend on
   --  the type: for an echo, its identifier and sequence number.

   Echo_Reply              : constant := 0;
   Destination_Unreachable : constant := 3;
   Echo_Request            : constant := 8;

   type Message is
      record
         Kind       : Octet := 0;
         Code       : Octet := 0;
         Identifier : Interfaces.Unsigned_16 := 0;
         Sequence   : Interfaces.Unsigned_16 := 0;
         --  The echo's: for another kind, the first and last two of
         --  the four bytes after the checksum.
      end record;

   procedure Parse
     (Data  : Octets;
      Item  : out Message;
      Valid : out Boolean);
   --  Read the message that is all of Data, an IPv4 packet's payload.
   --  Valid is False if Data is shorter than a header, or its checksum,
   --  which covers the whole message, is wrong. What follows the header
   --  starts at Data'First + Header_Size: an echo's data, or the packet
   --  that an error quotes.

   procedure Put_Echo
     (Data       : in out Octets;
      Kind       : Octet;
      Identifier : Interfaces.Unsigned_16;
      Sequence   : Interfaces.Unsigned_16;
      Payload    : Octets)
     with Pre => Data'Length = Header_Size + Payload'Length;
   --  Write an echo request or reply, as Kind is Echo_Request or
   --  Echo_Reply, with Payload as its data, as all of Data, with its
   --  checksum.

end Net.ICMP;
