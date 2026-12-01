package Net.Addresses is

   pragma Pure;

   --  Addresses as text, and the arithmetic of networks. The interfaces
   --  give addresses as strings (ADR 0007, section 3), such as
   --  "10.0.2.15".

   function Image (Address : IPv4_Address) return String;
   --  The dotted form: four decimal numbers, with no leading zeros.

   function Image (Address : MAC_Address) return String;
   --  Six pairs of lower-case hexadecimal digits, separated by colons:
   --  "52:55:0a:00:02:02".

   procedure Parse
     (Text    : String;
      Address : out IPv4_Address;
      Valid   : out Boolean);
   --  Read the dotted form: four decimal numbers from 0 to 255, separated
   --  by dots, with nothing before or after them. A number with a leading
   --  zero, such as "010", is refused, since some systems read it as
   --  octal. Address is 0 when Valid is False.

   function Mask (Length : Prefix_Length) return IPv4_Address;
   --  The network mask with Length leading ones.

   procedure Prefix_Of
     (Net_Mask : IPv4_Address;
      Length   : out Prefix_Length;
      Valid    : out Boolean);
   --  The prefix length of Net_Mask, such as 24 for 255.255.255.0.
   --  Valid is False, and Length 0, if its ones aren't all at the top.

   function On_Link
     (Address : IPv4_Address;
      Network : IPv4_Address;
      Length  : Prefix_Length)
      return Boolean
   is ((Address and Mask (Length)) = (Network and Mask (Length)));
   --  Whether Address is on the network of Network with prefix Length.

   function Is_Loopback (Address : IPv4_Address) return Boolean
   is ((Address and 16#FF00_0000#) = 16#7F00_0000#);
   --  Whether Address is in 127.0.0.0/8, the host's own loopback
   --  network, which is never on the wire (RFC 1122, 3.2.1.3).

   function Subnet_Broadcast
     (Address : IPv4_Address;
      Length  : Prefix_Length)
      return IPv4_Address
   is (Address or not Mask (Length));
   --  The broadcast address of Address's network.

end Net.Addresses;
