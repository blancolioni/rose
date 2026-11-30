package body Net.ARP is

   use type Ada.Streams.Stream_Element;
   use type Interfaces.Unsigned_16;

   Hardware_Ethernet : constant := 1;
   Protocol_IPv4     : constant := 16#0800#;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Data  : Octets;
      Item  : out Packet;
      Valid : out Boolean)
   is
      F : constant Index := Data'First;
   begin
      Item := (others => <>);
      Valid := False;

      if Data'Length < Packet_Size
        or else Get_16 (Data, F) /= Hardware_Ethernet
        or else Get_16 (Data, F + 2) /= Protocol_IPv4
        or else Data (F + 4) /= 6
        or else Data (F + 5) /= 4
      then
         return;
      end if;

      Item :=
        (Operation  => Get_16 (Data, F + 6),
         Sender_MAC => Get_MAC (Data, F + 8),
         Sender_IP  => Get_IPv4 (Data, F + 14),
         Target_MAC => Get_MAC (Data, F + 18),
         Target_IP  => Get_IPv4 (Data, F + 24));
      Valid := Item.Operation = Request or else Item.Operation = Reply;
   end Parse;

   ---------
   -- Put --
   ---------

   procedure Put
     (Data : in out Octets;
      Item : Packet)
   is
      F : constant Index := Data'First;
   begin
      Put_16 (Data, F, Hardware_Ethernet);
      Put_16 (Data, F + 2, Protocol_IPv4);
      Data (F + 4) := 6;
      Data (F + 5) := 4;
      Put_16 (Data, F + 6, Item.Operation);
      Put_MAC (Data, F + 8, Item.Sender_MAC);
      Put_IPv4 (Data, F + 14, Item.Sender_IP);
      Put_MAC (Data, F + 18, Item.Target_MAC);
      Put_IPv4 (Data, F + 24, Item.Target_IP);
   end Put;

end Net.ARP;
