with Net.Checksums;

package body Net.IPv4 is

   use Interfaces;
   use type Ada.Streams.Stream_Element;

   procedure Parse_Header
     (Data   : Octets;
      Whole  : Boolean;
      Item   : out Header;
      Result : out Parse_Result);
   --  Parse, if Whole, or Parse_Quoted, if not.

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Data   : Octets;
      Item   : out Header;
      Result : out Parse_Result)
   is
   begin
      Parse_Header (Data, True, Item, Result);
   end Parse;

   ------------------
   -- Parse_Header --
   ------------------

   procedure Parse_Header
     (Data   : Octets;
      Whole  : Boolean;
      Item   : out Header;
      Result : out Parse_Result)
   is
      F : constant Index := Data'First;
   begin
      Item := (others => <>);

      if Data'Length < Min_Header_Size then
         Result := Too_Short;
         return;
      elsif Data (F) / 16 /= 4 then
         Result := Not_Version_4;
         return;
      end if;

      declare
         Header_Length : constant Natural := Natural (Data (F) mod 16) * 4;
         Total_Length  : constant Natural := Natural (Get_16 (Data, F + 2));
         Flags         : constant Unsigned_16 := Get_16 (Data, F + 6);
      begin
         if Header_Length < Min_Header_Size
           or else Header_Length > Data'Length
         then
            Result := Bad_Header_Length;
            return;
         elsif Total_Length < Header_Length
           or else (Whole and then Total_Length > Data'Length)
         then
            Result := Bad_Total_Length;
            return;
         elsif Checksums.Checksum
           (Data (F .. F + Index (Header_Length) - 1)) /= 0
         then
            Result := Bad_Checksum;
            return;
         end if;

         Item :=
           (Header_Length   => Header_Length,
            Total_Length    => Total_Length,
            Identification  => Get_16 (Data, F + 4),
            Dont_Fragment   => (Flags and 16#4000#) /= 0,
            More_Fragments  => (Flags and 16#2000#) /= 0,
            Fragment_Offset => Natural (Flags and 16#1FFF#),
            Time_To_Live    => Data (F + 8),
            Protocol        => Data (F + 9),
            Source          => Get_IPv4 (Data, F + 12),
            Destination     => Get_IPv4 (Data, F + 16));
         Result := Valid;
      end;
   end Parse_Header;

   ------------------
   -- Parse_Quoted --
   ------------------

   procedure Parse_Quoted
     (Data   : Octets;
      Item   : out Header;
      Result : out Parse_Result)
   is
   begin
      Parse_Header (Data, False, Item, Result);
   end Parse_Quoted;

   ---------
   -- Put --
   ---------

   procedure Put
     (Data           : in out Octets;
      Source         : IPv4_Address;
      Destination    : IPv4_Address;
      Protocol       : Octet;
      Identification : Unsigned_16;
      Payload_Length : Natural)
   is
      F : constant Index := Data'First;
   begin
      Data (F) := 16#45#;
      Data (F + 1) := 0;
      Put_16 (Data, F + 2, Unsigned_16 (Min_Header_Size + Payload_Length));
      Put_16 (Data, F + 4, Identification);
      Put_16 (Data, F + 6, 16#4000#);
      Data (F + 8) := Default_Time_To_Live;
      Data (F + 9) := Protocol;
      Put_16 (Data, F + 10, 0);
      Put_IPv4 (Data, F + 12, Source);
      Put_IPv4 (Data, F + 16, Destination);
      Put_16 (Data, F + 10,
              Checksums.Checksum (Data (F .. F + Min_Header_Size - 1)));
   end Put;

end Net.IPv4;
