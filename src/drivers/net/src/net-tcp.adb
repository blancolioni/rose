with Net.Checksums;
with Net.IPv4;

package body Net.TCP is

   use type Interfaces.Unsigned_16;
   use type Octet;

   Option_End  : constant := 0;
   Option_NOP  : constant := 1;
   Option_MSS  : constant := 2;

   Bit_FIN : constant := 16#01#;
   Bit_SYN : constant := 16#02#;
   Bit_RST : constant := 16#04#;
   Bit_PSH : constant := 16#08#;
   Bit_ACK : constant := 16#10#;
   Bit_URG : constant := 16#20#;

   procedure Parse_Options
     (Options : Octets;
      MSS     : out Natural;
      Valid   : out Boolean);
   --  Find the size option in Options, the header after its first 20
   --  bytes. MSS is 0 if there is none.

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

      if Data'Length < Min_Header_Size then
         Result := Too_Short;
         return;
      end if;

      declare
         Offset : constant Natural := Natural (Data (F + 12) / 16) * 4;
         Bits   : constant Octet := Data (F + 13);
      begin
         if Offset < Min_Header_Size or else Offset > Data'Length then
            Result := Bad_Offset;
            return;
         end if;

         Item :=
           (Source_Port      => Get_16 (Data, F),
            Destination_Port => Get_16 (Data, F + 2),
            Sequence         => Get_32 (Data, F + 4),
            Acknowledgement  => Get_32 (Data, F + 8),
            Control          =>
              (URG => (Bits and Bit_URG) /= 0,
               ACK => (Bits and Bit_ACK) /= 0,
               PSH => (Bits and Bit_PSH) /= 0,
               RST => (Bits and Bit_RST) /= 0,
               SYN => (Bits and Bit_SYN) /= 0,
               FIN => (Bits and Bit_FIN) /= 0),
            Window           => Get_16 (Data, F + 14),
            Urgent           => Get_16 (Data, F + 18),
            MSS              => 0,
            Header_Length    => Offset);

         declare
            Valid : Boolean;
         begin
            Parse_Options
              (Data (F + Min_Header_Size .. F + Index (Offset) - 1),
               Item.MSS, Valid);
            if not Valid then
               Result := Bad_Option;
               return;
            end if;
         end;
      end;

      if Checksums.Finish
        (Checksums.Add
           (Checksums.Pseudo_Header
              (Source, Destination, IPv4.Protocol_TCP, Data'Length),
            Data)) /= 0
      then
         Result := Bad_Checksum;
         return;
      end if;

      Result := Valid;
   end Parse;

   -------------------
   -- Parse_Options --
   -------------------

   procedure Parse_Options
     (Options : Octets;
      MSS     : out Natural;
      Valid   : out Boolean)
   is
      I : Index := Options'First;
   begin
      MSS := 0;
      Valid := True;

      while I <= Options'Last loop
         case Options (I) is
            when Option_End =>
               return;
            when Option_NOP =>
               I := I + 1;
            when others =>

               --  Every other option has a length, which counts its kind
               --  and length bytes.

               if I = Options'Last
                 or else Options (I + 1) < 2
                 or else Index (Options (I + 1)) > Options'Last - I + 1
               then
                  Valid := False;
                  return;
               end if;

               if Options (I) = Option_MSS then
                  if Options (I + 1) /= MSS_Option_Size then
                     Valid := False;
                     return;
                  end if;
                  MSS := Natural (Get_16 (Options, I + 2));
               end if;

               I := I + Index (Options (I + 1));
         end case;
      end loop;
   end Parse_Options;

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
              Sequence         => Get_32 (Data, Data'First + 4),
              others           => <>);
   end Ports_Of;

   ---------
   -- Put --
   ---------

   procedure Put
     (Data        : in out Octets;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Item        : Header;
      Payload     : Octets)
   is
      F    : constant Index := Data'First;
      Size : constant Natural := Header_Size (Item);
      C    : Control_Bits renames Item.Control;
   begin
      Put_16 (Data, F, Item.Source_Port);
      Put_16 (Data, F + 2, Item.Destination_Port);
      Put_32 (Data, F + 4, Item.Sequence);
      Put_32 (Data, F + 8, Item.Acknowledgement);
      Data (F + 12) := Octet (Size / 4) * 16;
      Data (F + 13) :=
        (if C.URG then Bit_URG else 0)
        or (if C.ACK then Bit_ACK else 0)
        or (if C.PSH then Bit_PSH else 0)
        or (if C.RST then Bit_RST else 0)
        or (if C.SYN then Bit_SYN else 0)
        or (if C.FIN then Bit_FIN else 0);
      Put_16 (Data, F + 14, Item.Window);
      Put_16 (Data, F + 16, 0);
      Put_16 (Data, F + 18, Item.Urgent);

      if Item.MSS > 0 then
         Data (F + 20) := Option_MSS;
         Data (F + 21) := MSS_Option_Size;
         Put_16 (Data, F + 22, Interfaces.Unsigned_16 (Item.MSS));
      end if;

      Data (F + Index (Size) .. Data'Last) := Payload;

      --  Unlike UDP's, TCP's checksum is never left out, so 0 is sent as
      --  it is.

      Put_16
        (Data, F + 16,
         Checksums.Finish
           (Checksums.Add
              (Checksums.Pseudo_Header
                 (Source, Destination, IPv4.Protocol_TCP, Data'Length),
               Data)));
   end Put;

end Net.TCP;
