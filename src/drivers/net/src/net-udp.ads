with Interfaces;

package Net.UDP is

   pragma Pure;

   --  UDP headers (RFC 768), with the checksum over the IPv4
   --  pseudo-header (#298). Ironclad's networking-udp was the reference
   --  for the layout; no code is copied from it.

   Header_Size : constant := 8;
   --  The source port, the destination port, the length, which counts
   --  the header, and the checksum.

   subtype Port_Number is Interfaces.Unsigned_16;

   type Header is
      record
         Source_Port      : Port_Number := 0;
         Destination_Port : Port_Number := 0;
         Length           : Natural := Header_Size;
         --  In bytes, with the header.
      end record;

   type Parse_Result is
     (Valid,
      Too_Short,     --  Shorter than a header.
      Bad_Length,    --  Under a header, or more than the data.
      Bad_Checksum);

   procedure Parse
     (Data        : Octets;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Item        : out Header;
      Result      : out Parse_Result);
   --  Read the datagram at the start of Data, the payload of an IPv4
   --  packet from Source to Destination, and check it. The datagram is
   --  the first Item.Length bytes, and its payload starts Header_Size
   --  bytes in. A checksum of 0 means that the sender computed none, and
   --  is accepted.

   procedure Put
     (Data             : in out Octets;
      Source           : IPv4_Address;
      Destination      : IPv4_Address;
      Source_Port      : Port_Number;
      Destination_Port : Port_Number;
      Payload          : Octets)
     with Pre => Data'Length = Header_Size + Payload'Length
                 and then Data'Length <= 65_535;
   --  Write a datagram with Payload, as all of Data, with its checksum
   --  for an IPv4 packet from Source to Destination.

   function Ports_Of
     (Data : Octets)
      return Header
     with Pre => Data'Length >= 4;
   --  The ports of a datagram of which only the start is known, such as
   --  the 8 bytes that an ICMP error quotes: Length is Header_Size.

end Net.UDP;
