with Interfaces;

package Net.TCP is

   pragma Pure;

   --  TCP headers (RFC 9293, section 3.1), with the checksum over the
   --  IPv4 pseudo-header (#301). The only option that is read or written
   --  is the maximum segment size; the others are skipped. Ironclad's
   --  networking-tcp was the reference for the layout; no code is copied
   --  from it.

   use type Interfaces.Unsigned_32;

   Min_Header_Size : constant := 20;
   Max_Header_Size : constant := 60;
   --  The data offset counts 32-bit words, in four bits.

   MSS_Option_Size : constant := 4;
   --  Kind 2, length 4, and the size: a header that carries it, in a
   --  SYN, is 24 bytes.

   Default_MSS : constant := 536;
   --  The maximum segment size to send to a peer that gave none (RFC
   --  9293, section 3.7.1).

   subtype Port_Number is Interfaces.Unsigned_16;

   subtype Sequence_Number is Interfaces.Unsigned_32;
   --  Sequence and acknowledgement numbers wrap around: compare them
   --  with Before, never with "<".

   type Control_Bits is
      record
         URG : Boolean := False;
         ACK : Boolean := False;
         PSH : Boolean := False;
         RST : Boolean := False;
         SYN : Boolean := False;
         FIN : Boolean := False;
      end record;

   type Header is
      record
         Source_Port      : Port_Number := 0;
         Destination_Port : Port_Number := 0;
         Sequence         : Sequence_Number := 0;
         Acknowledgement  : Sequence_Number := 0;
         Control          : Control_Bits := (others => False);
         Window           : Interfaces.Unsigned_16 := 0;
         Urgent           : Interfaces.Unsigned_16 := 0;
         MSS              : Natural := 0;
         --  The maximum segment size option, or 0 if there is none.
         Header_Length    : Natural := Min_Header_Size;
         --  In bytes, with the options: where the payload starts. Put
         --  works it out, and ignores this.
      end record;

   type Parse_Result is
     (Valid,
      Too_Short,      --  Shorter than a header.
      Bad_Offset,     --  The data offset is under 20 bytes, or more
                      --  than the data.
      Bad_Option,     --  An option runs past the header, or the size
                      --  option has the wrong length.
      Bad_Checksum);

   procedure Parse
     (Data        : Octets;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Item        : out Header;
      Result      : out Parse_Result);
   --  Read the segment that is all of Data, the payload of an IPv4 packet
   --  from Source to Destination, and check it. TCP has no length of its
   --  own: the segment ends where the packet does. Its payload starts
   --  Item.Header_Length bytes in.

   function Header_Size (Item : Header) return Natural
   is (if Item.MSS > 0 then Min_Header_Size + MSS_Option_Size
       else Min_Header_Size);
   --  The size of the header that Put writes for Item.

   procedure Put
     (Data        : in out Octets;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Item        : Header;
      Payload     : Octets)
     with Pre => Item.MSS <= 65_535
                 and then Data'Length = Header_Size (Item) + Payload'Length
                 and then Data'Length <= 65_535;
   --  Write a segment with Payload, as all of Data, with its checksum
   --  for an IPv4 packet from Source to Destination. The size option is
   --  written if Item.MSS is more than 0.

   function Segment_Length
     (Item           : Header;
      Payload_Length : Natural)
      return Sequence_Number
   is (Sequence_Number (Payload_Length)
       + (if Item.Control.SYN then 1 else 0)
       + (if Item.Control.FIN then 1 else 0))
     with Pre => Payload_Length <= 65_535;
   --  How much of the sequence space the segment uses: SYN and FIN count
   --  one each (RFC 9293, section 3.4).

   function Ports_Of
     (Data : Octets)
      return Header
     with Pre => Data'Length >= 8;
   --  The ports and sequence number of a segment of which only the start
   --  is known, such as the 8 bytes that an ICMP error quotes.

   function Before (Left, Right : Sequence_Number) return Boolean
   is (Left /= Right and then Right - Left < 2 ** 31);
   --  Whether Left comes before Right in sequence space, where numbers
   --  wrap around (RFC 9293, section 3.4). Of two numbers 2 ** 31 apart,
   --  neither is before the other.

   function At_Or_Before (Left, Right : Sequence_Number) return Boolean
   is (Left = Right or else Before (Left, Right));

end Net.TCP;
