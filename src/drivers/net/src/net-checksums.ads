with Interfaces;

package Net.Checksums is

   pragma Pure;

   --  The Internet checksum (RFC 1071): the one's complement of the one's
   --  complement sum of the data's 16-bit words. IPv4 sums its header;
   --  ICMP, UDP and TCP will sum their messages, UDP and TCP with a
   --  pseudo-header first, which is why a sum can be added to.

   type Sum is private;

   Empty : constant Sum;

   function Add (Total : Sum; Data : Octets) return Sum;
   --  Total with Data's words added. Data of odd length ends with a zero
   --  byte, as RFC 1071 says, so only the last part of a message may have
   --  an odd length.

   function Finish (Total : Sum) return Interfaces.Unsigned_16;
   --  The checksum: the sum folded to 16 bits, and complemented.

   function Checksum (Data : Octets) return Interfaces.Unsigned_16
   is (Finish (Add (Empty, Data)));
   --  The checksum of Data. Data whose checksum field holds its
   --  checksum gives 0.

   function Pseudo_Header
     (Source      : IPv4_Address;
      Destination : IPv4_Address;
      Protocol    : Octet;
      Length      : Natural)
      return Sum
     with Pre => Length <= 65_535;
   --  The sum of the IPv4 pseudo-header that UDP and TCP sum before
   --  their messages: the addresses, the protocol and the message's
   --  length, with its header.

private

   type Sum is new Interfaces.Unsigned_32;
   --  Folded after each word, so that it never overflows.

   Empty : constant Sum := 0;

end Net.Checksums;
