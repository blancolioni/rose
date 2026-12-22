package body Rose.USB.Descriptors is

   use Rose.Words;

   function Decimal (Value : Natural) return String;
   --  Value without a leading space

   function Hex_4 (Value : Word_16) return String;
   --  Value as four lower case hexadecimal digits

   function Word_16_At
     (Bytes    : Byte_Array;
      Position : Positive)
      return Word_16
   is (Word_16 (Bytes (Position)) + 256 * Word_16 (Bytes (Position + 1)));
   --  The little-endian 16 bits at Position

   -------------
   -- Decimal --
   -------------

   function Decimal (Value : Natural) return String is
      Image : constant String := Natural'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   -----------
   -- Hex_4 --
   -----------

   function Hex_4 (Value : Word_16) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. 4);
      Rest      : Word_16 := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digits_Of (Natural (Rest mod 16) + 1);
         Rest := Rest / 16;
      end loop;
      return Result;
   end Hex_4;

   ------------------------
   -- Read_Configuration --
   ------------------------

   procedure Read_Configuration
     (Bytes         : Byte_Array;
      Configuration : out Configuration_Descriptor;
      Valid         : out Boolean)
   is
      Position : Positive;
      Current  : Natural := 0;
      --  The interface that endpoints belong to, or 0 before the first,
      --  or if it was skipped
   begin
      Configuration := (others => <>);
      Valid := Total_Length (Bytes) > 0;

      if not Valid then
         return;
      end if;

      Configuration.Total_Length := Word_16_At (Bytes, Bytes'First + 2);
      Configuration.Value := Bytes (Bytes'First + 5);
      Configuration.Attributes := Bytes (Bytes'First + 7);
      Configuration.Max_Power := Bytes (Bytes'First + 8);

      Position := Bytes'First + Natural (Bytes (Bytes'First));
      while Position <= Bytes'Last loop
         declare
            Length : constant Natural := Natural (Bytes (Position));
         begin
            if Length < 2 or else Position + Length - 1 > Bytes'Last then
               Valid := False;
               return;
            end if;

            case Bytes (Position + 1) is
               when Interface_Type =>
                  if Length < 9 then
                     Valid := False;
                     return;
                  end if;

                  if Configuration.Interface_Count < Max_Interfaces then
                     Configuration.Interface_Count :=
                       Configuration.Interface_Count + 1;
                     Current := Configuration.Interface_Count;
                     Configuration.Interfaces (Current) :=
                       (Number         => Bytes (Position + 2),
                        Alternate      => Bytes (Position + 3),
                        Class          => Bytes (Position + 5),
                        Subclass       => Bytes (Position + 6),
                        Protocol       => Bytes (Position + 7),
                        Endpoint_Count => 0,
                        Endpoints      => <>);
                  else
                     Current := 0;
                  end if;

               when Endpoint_Type =>
                  if Length < 7 then
                     Valid := False;
                     return;
                  end if;

                  if Current > 0 then
                     declare
                        Item : Interface_Descriptor renames
                                 Configuration.Interfaces (Current);
                     begin
                        if Item.Endpoint_Count < Max_Endpoints then
                           Item.Endpoint_Count := Item.Endpoint_Count + 1;
                           Item.Endpoints (Item.Endpoint_Count) :=
                             (Address         => Bytes (Position + 2),
                              Attributes      => Bytes (Position + 3),
                              Max_Packet_Size =>
                                Word_16_At (Bytes, Position + 4),
                              Interval        => Bytes (Position + 6));
                        end if;
                     end;
                  end if;

               when others =>
                  null;
            end case;

            Position := Position + Length;
         end;
      end loop;
   end Read_Configuration;

   -----------------
   -- Read_Device --
   -----------------

   procedure Read_Device
     (Bytes  : Byte_Array;
      Device : out Device_Descriptor;
      Valid  : out Boolean)
   is
      F : constant Positive := Bytes'First;
   begin
      Device := (others => <>);
      Valid := Bytes'Length >= Device_Length
        and then Bytes (F) >= Device_Length
        and then Bytes (F + 1) = Device_Type;

      if Valid then
         Device :=
           (USB_Version         => Word_16_At (Bytes, F + 2),
            Class               => Bytes (F + 4),
            Subclass            => Bytes (F + 5),
            Protocol            => Bytes (F + 6),
            Max_Packet_Size     => Bytes (F + 7),
            Vendor              => Word_16_At (Bytes, F + 8),
            Product             => Word_16_At (Bytes, F + 10),
            Release             => Word_16_At (Bytes, F + 12),
            Configuration_Count => Bytes (F + 17));
      end if;
   end Read_Device;

   -------------
   -- Summary --
   -------------

   function Summary
     (Device        : Device_Descriptor;
      Configuration : Configuration_Descriptor;
      Speed         : Speed_Type)
      return String
   is
      function Interfaces_From (Index : Positive) return String;
      --  The first alternate settings of the interfaces from Index on

      function Interface_Total return Natural;
      --  How many interfaces have their first alternate setting listed

      ---------------------
      -- Interface_Total --
      ---------------------

      function Interface_Total return Natural is
         Total : Natural := 0;
      begin
         for I in 1 .. Configuration.Interface_Count loop
            if Configuration.Interfaces (I).Alternate = 0 then
               Total := Total + 1;
            end if;
         end loop;
         return Total;
      end Interface_Total;

      ---------------------
      -- Interfaces_From --
      ---------------------

      function Interfaces_From (Index : Positive) return String is
      begin
         if Index > Configuration.Interface_Count then
            return "";
         end if;

         declare
            Item : Interface_Descriptor renames
                     Configuration.Interfaces (Index);
            Rest : constant String := Interfaces_From (Index + 1);
         begin
            if Item.Alternate /= 0 then
               return Rest;
            end if;

            return "class " & Decimal (Natural (Item.Class))
              & " subclass " & Decimal (Natural (Item.Subclass))
              & " protocol " & Decimal (Natural (Item.Protocol))
              & (if Rest = "" then "" else "; " & Rest);
         end;
      end Interfaces_From;

      Total : constant Natural := Interface_Total;

   begin
      return "device " & Hex_4 (Device.Vendor) & ":" & Hex_4 (Device.Product)
        & " class " & Decimal (Natural (Device.Class))
        & " (" & Speed_Name (Speed) & "), "
        & (if Total = 0 then "no interfaces"
           else Decimal (Total)
           & (if Total = 1 then " interface: " else " interfaces: ")
           & Interfaces_From (1));
   end Summary;

   ------------------
   -- Total_Length --
   ------------------

   function Total_Length (Bytes : Byte_Array) return Natural is
      F : constant Positive := Bytes'First;
   begin
      if Bytes'Length < Configuration_Length
        or else Bytes (F) < Configuration_Length
        or else Bytes (F + 1) /= Configuration_Type
      then
         return 0;
      end if;

      return Natural'Max
        (Configuration_Length, Natural (Word_16_At (Bytes, F + 2)));
   end Total_Length;

end Rose.USB.Descriptors;
