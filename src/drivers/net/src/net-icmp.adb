with Net.Checksums;

package body Net.ICMP is

   use type Interfaces.Unsigned_16;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Data  : Octets;
      Item  : out Message;
      Valid : out Boolean)
   is
      F : constant Index := Data'First;
   begin
      Item := (others => <>);
      Valid := Data'Length >= Header_Size
        and then Checksums.Checksum (Data) = 0;
      if Valid then
         Item :=
           (Kind       => Data (F),
            Code       => Data (F + 1),
            Identifier => Get_16 (Data, F + 4),
            Sequence   => Get_16 (Data, F + 6));
      end if;
   end Parse;

   --------------
   -- Put_Echo --
   --------------

   procedure Put_Echo
     (Data       : in out Octets;
      Kind       : Octet;
      Identifier : Interfaces.Unsigned_16;
      Sequence   : Interfaces.Unsigned_16;
      Payload    : Octets)
   is
      F : constant Index := Data'First;
   begin
      Data (F) := Kind;
      Data (F + 1) := 0;
      Put_16 (Data, F + 2, 0);
      Put_16 (Data, F + 4, Identifier);
      Put_16 (Data, F + 6, Sequence);
      Data (F + Header_Size .. Data'Last) := Payload;
      Put_16 (Data, F + 2, Checksums.Checksum (Data));
   end Put_Echo;

end Net.ICMP;
