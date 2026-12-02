with Net;

package DNS is

   pragma Pure;

   --  The protocol code of the resolver, dns (ADR 0007, section 4, #300):
   --  DNS messages, and the queries and cache of a resolver. Like net's,
   --  these packages need nothing from Rose, so that they are tested on
   --  the host ("make test-dns"). They use net's octets, addresses and
   --  time, and read a message a byte at a time, so that they can be
   --  proved later (#42).
   --
   --  Ironclad's networking-dns (GPL v3 or later, as Rose is) was a
   --  reference only. No code is copied from it.

   subtype Octet is Net.Octet;
   subtype Octets is Net.Octets;
   subtype Index is Net.Index;
   subtype IPv4_Address is Net.IPv4_Address;
   subtype Time is Net.Time;

   Max_Name_Length : constant := 253;
   --  The longest name in its dotted form, with no final dot (RFC 1035,
   --  2.3.4: 255 octets on the wire).

   Max_Label_Length : constant := 63;

   subtype Name_Length is Natural range 0 .. Max_Name_Length;

   type Name_Text is
      record
         Length : Name_Length := 0;
         Text   : String (1 .. Max_Name_Length) := (others => ' ');
      end record;
   --  A name in its dotted form, in lower case, with no final dot.

   function Image (Name : Name_Text) return String
   is (Name.Text (1 .. Name.Length));

   procedure Normalize
     (Text  : String;
      Name  : out Name_Text;
      Valid : out Boolean);
   --  Text as a name: in lower case, with a final dot dropped. Valid is
   --  False if it is empty, longer than Max_Name_Length, has an empty
   --  label or one longer than Max_Label_Length, or has a character that
   --  isn't a letter, a digit, a hyphen or an underscore.

end DNS;
