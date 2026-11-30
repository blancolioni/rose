package body Net.Ethernet is

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Frame : Octets;
      Item  : out Header;
      Valid : out Boolean)
   is
   begin
      Item := (others => <>);
      Valid := Frame'Length >= Header_Size;
      if Valid then
         Item :=
           (Destination => Get_MAC (Frame, Frame'First),
            Source      => Get_MAC (Frame, Frame'First + 6),
            Ether_Type  => Get_16 (Frame, Frame'First + 12));
      end if;
   end Parse;

   ---------
   -- Put --
   ---------

   procedure Put
     (Frame : in out Octets;
      Item  : Header)
   is
   begin
      Put_MAC (Frame, Frame'First, Item.Destination);
      Put_MAC (Frame, Frame'First + 6, Item.Source);
      Put_16 (Frame, Frame'First + 12, Item.Ether_Type);
   end Put;

end Net.Ethernet;
