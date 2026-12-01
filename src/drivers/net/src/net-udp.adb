with Net.Checksums;
with Net.IPv4;

package body Net.UDP is

   use type Interfaces.Unsigned_16;

   function Pseudo_Header
     (Source      : IPv4_Address;
      Destination : IPv4_Address;
      Length      : Natural)
      return Checksums.Sum
     with Pre => Length <= 65_535;
   --  The sum of the pseudo-header: the addresses, the protocol and the
   --  datagram's length.

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Data        : Octets;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Item        : out Header;
      Result      : out Parse_Result)
   is
      F : constant Index := Data'First;
   begin
      Item := (others => <>);

      if Data'Length < Header_Size then
         Result := Too_Short;
         return;
      end if;

      Item :=
        (Source_Port      => Get_16 (Data, F),
         Destination_Port => Get_16 (Data, F + 2),
         Length           => Natural (Get_16 (Data, F + 4)));

      if Item.Length < Header_Size or else Item.Length > Data'Length then
         Result := Bad_Length;
         return;
      end if;

      if Get_16 (Data, F + 6) /= 0
        and then Checksums.Finish
          (Checksums.Add
             (Pseudo_Header (Source, Destination, Item.Length),
              Data (F .. F + Index (Item.Length) - 1))) /= 0
      then
         Result := Bad_Checksum;
         return;
      end if;

      Result := Valid;
   end Parse;

   --------------
   -- Ports_Of --
   --------------

   function Ports_Of
     (Data : Octets)
      return Header
   is
   begin
      return (Source_Port      => Get_16 (Data, Data'First),
              Destination_Port => Get_16 (Data, Data'First + 2),
              Length           => Header_Size);
   end Ports_Of;

   -------------------
   -- Pseudo_Header --
   -------------------

   function Pseudo_Header
     (Source      : IPv4_Address;
      Destination : IPv4_Address;
      Length      : Natural)
      return Checksums.Sum
   is
      Pseudo : Octets (1 .. 12) := (others => 0);
   begin
      Put_IPv4 (Pseudo, 1, Source);
      Put_IPv4 (Pseudo, 5, Destination);
      Pseudo (10) := IPv4.Protocol_UDP;
      Put_16 (Pseudo, 11, Interfaces.Unsigned_16 (Length));
      return Checksums.Add (Checksums.Empty, Pseudo);
   end Pseudo_Header;

   ---------
   -- Put --
   ---------

   procedure Put
     (Data             : in out Octets;
      Source           : IPv4_Address;
      Destination      : IPv4_Address;
      Source_Port      : Port_Number;
      Destination_Port : Port_Number;
      Payload          : Octets)
   is
      F   : constant Index := Data'First;
      Sum : Interfaces.Unsigned_16;
   begin
      Put_16 (Data, F, Source_Port);
      Put_16 (Data, F + 2, Destination_Port);
      Put_16 (Data, F + 4, Interfaces.Unsigned_16 (Data'Length));
      Put_16 (Data, F + 6, 0);
      Data (F + Header_Size .. Data'Last) := Payload;

      --  A checksum of 0 would mean none, so 0 is sent as its other
      --  form, all ones (RFC 768).

      Sum := Checksums.Finish
        (Checksums.Add
           (Pseudo_Header (Source, Destination, Data'Length), Data));
      Put_16 (Data, F + 6, (if Sum = 0 then 16#FFFF# else Sum));
   end Put;

end Net.UDP;
