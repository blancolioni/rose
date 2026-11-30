with Ada.Streams;
with Interfaces;

package Net is

   pragma Pure;

   --  The protocol code of the network server, net (ADR 0007, #296):
   --  Ethernet, ARP and IPv4. These packages need nothing from Rose, so
   --  that they are tested on the host ("make test-net"). They read and
   --  write a frame a byte at a time, rather than laying records over it,
   --  so that they can be proved later (#42).
   --
   --  Ironclad's networking packages (GPL v3 or later, as Rose is) were
   --  the reference for the layouts and the checksum. No code is copied
   --  from them: they lay records over frames, and their ARP has no
   --  resolution and their IPv4 no routing.

   subtype Octet is Ada.Streams.Stream_Element;
   subtype Octets is Ada.Streams.Stream_Element_Array;
   subtype Index is Ada.Streams.Stream_Element_Offset;

   use type Ada.Streams.Stream_Element_Offset;

   type MAC_Address is mod 2 ** 48;
   --  As Devices.Network_Device gives it: the first byte on the wire in
   --  bits 47 .. 40, and the last in bits 7 .. 0.

   Broadcast_MAC : constant MAC_Address := MAC_Address'Last;

   type IPv4_Address is mod 2 ** 32;
   --  The first number of the dotted form in bits 31 .. 24.

   Any_Address       : constant IPv4_Address := 0;
   Broadcast_Address : constant IPv4_Address := IPv4_Address'Last;

   subtype Prefix_Length is Natural range 0 .. 32;

   subtype Time is Interfaces.Unsigned_64;
   --  Milliseconds since any start: only differences matter.

   function Get_16
     (Data : Octets;
      At_Index : Index)
      return Interfaces.Unsigned_16
     with Pre => At_Index >= Data'First
                 and then At_Index < Data'Last;
   --  The big-endian number at At_Index.

   function Get_32
     (Data : Octets;
      At_Index : Index)
      return Interfaces.Unsigned_32
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 3;

   function Get_MAC
     (Data : Octets;
      At_Index : Index)
      return MAC_Address
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 5;

   function Get_IPv4
     (Data : Octets;
      At_Index : Index)
      return IPv4_Address
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 3;

   procedure Put_16
     (Data     : in out Octets;
      At_Index : Index;
      Value    : Interfaces.Unsigned_16)
     with Pre => At_Index >= Data'First
                 and then At_Index < Data'Last;

   procedure Put_32
     (Data     : in out Octets;
      At_Index : Index;
      Value    : Interfaces.Unsigned_32)
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 3;

   procedure Put_MAC
     (Data     : in out Octets;
      At_Index : Index;
      Value    : MAC_Address)
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 5;

   procedure Put_IPv4
     (Data     : in out Octets;
      At_Index : Index;
      Value    : IPv4_Address)
     with Pre => At_Index >= Data'First
                 and then At_Index <= Data'Last - 3;

end Net;
