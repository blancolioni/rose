with Interfaces;

package Net.Ethernet is

   pragma Pure;

   --  Ethernet II frames, without the preamble and the frame check
   --  sequence, which the card adds and checks
   --  (Devices.Network_Device).

   Header_Size      : constant := 14;
   Min_Frame_Size   : constant := 60;
   --  A shorter frame is padded with zeros when it is sent.
   Max_Payload_Size : constant := 1500;
   Max_Frame_Size   : constant := Header_Size + Max_Payload_Size;

   Type_IPv4 : constant := 16#0800#;
   Type_ARP  : constant := 16#0806#;

   type Header is
      record
         Destination : MAC_Address := 0;
         Source      : MAC_Address := 0;
         Ether_Type  : Interfaces.Unsigned_16 := 0;
      end record;

   procedure Parse
     (Frame : Octets;
      Item  : out Header;
      Valid : out Boolean);
   --  Read Frame's header. Valid is False if Frame is shorter than a
   --  header. The payload is what follows it, from
   --  Frame'First + Header_Size.

   procedure Put
     (Frame : in out Octets;
      Item  : Header)
     with Pre => Frame'Length >= Header_Size;
   --  Write Item at the start of Frame.

end Net.Ethernet;
