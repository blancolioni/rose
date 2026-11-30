with Interfaces;

package Net.IPv4 is

   pragma Pure;

   --  IPv4 headers (RFC 791). net sends headers without options, and
   --  reads options only to skip them.

   Min_Header_Size : constant := 20;
   Max_Packet_Size : constant := 65_535;

   Protocol_ICMP : constant := 1;
   Protocol_TCP  : constant := 6;
   Protocol_UDP  : constant := 17;

   Default_Time_To_Live : constant := 64;

   type Header is
      record
         Header_Length   : Natural := Min_Header_Size;
         --  In bytes, with the options.
         Total_Length    : Natural := Min_Header_Size;
         --  In bytes, with the header.
         Identification  : Interfaces.Unsigned_16 := 0;
         Dont_Fragment   : Boolean := True;
         More_Fragments  : Boolean := False;
         Fragment_Offset : Natural := 0;
         --  In units of 8 bytes.
         Time_To_Live    : Octet := Default_Time_To_Live;
         Protocol        : Octet := 0;
         Source          : IPv4_Address := 0;
         Destination     : IPv4_Address := 0;
      end record;

   type Parse_Result is
     (Valid,
      Too_Short,          --  Shorter than a header.
      Not_Version_4,
      Bad_Header_Length,  --  Under 20 bytes, or more than the data.
      Bad_Total_Length,   --  Under the header, or more than the data.
      Bad_Checksum);

   procedure Parse
     (Data   : Octets;
      Item   : out Header;
      Result : out Parse_Result);
   --  Read the header at the start of Data, an Ethernet frame's payload,
   --  and check it. Data can be longer than the packet, since a short
   --  frame is padded: the packet is the first Item.Total_Length bytes,
   --  and its payload starts Item.Header_Length bytes in.

   procedure Parse_Quoted
     (Data   : Octets;
      Item   : out Header;
      Result : out Parse_Result);
   --  As Parse, for the header that an ICMP error quotes (RFC 792): the
   --  packet's header and only the first 8 bytes of its payload, so the
   --  packet's total length isn't checked against Data.

   function Is_Fragment (Item : Header) return Boolean
   is (Item.More_Fragments or else Item.Fragment_Offset /= 0);
   --  Whether Item's packet is part of a larger one. net drops these, as
   --  it doesn't reassemble packets (#296).

   procedure Put
     (Data           : in out Octets;
      Source         : IPv4_Address;
      Destination    : IPv4_Address;
      Protocol       : Octet;
      Identification : Interfaces.Unsigned_16;
      Payload_Length : Natural)
     with Pre => Data'Length >= Min_Header_Size
                 and then Payload_Length
                   <= Max_Packet_Size - Min_Header_Size;
   --  Write a header without options at the start of Data, with Don't
   --  Fragment set, the default time to live, and its checksum.

end Net.IPv4;
