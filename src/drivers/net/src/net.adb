package body Net is

   use Interfaces;

   ------------
   -- Get_16 --
   ------------

   function Get_16
     (Data : Octets;
      At_Index : Index)
      return Unsigned_16
   is
   begin
      return Shift_Left (Unsigned_16 (Data (At_Index)), 8)
        or Unsigned_16 (Data (At_Index + 1));
   end Get_16;

   ------------
   -- Get_32 --
   ------------

   function Get_32
     (Data : Octets;
      At_Index : Index)
      return Unsigned_32
   is
      Result : Unsigned_32 := 0;
   begin
      for I in At_Index .. At_Index + 3 loop
         Result := Shift_Left (Result, 8) or Unsigned_32 (Data (I));
      end loop;
      return Result;
   end Get_32;

   --------------
   -- Get_IPv4 --
   --------------

   function Get_IPv4
     (Data : Octets;
      At_Index : Index)
      return IPv4_Address
   is
   begin
      return IPv4_Address (Get_32 (Data, At_Index));
   end Get_IPv4;

   -------------
   -- Get_MAC --
   -------------

   function Get_MAC
     (Data : Octets;
      At_Index : Index)
      return MAC_Address
   is
      Result : Unsigned_64 := 0;
   begin
      for I in At_Index .. At_Index + 5 loop
         Result := Shift_Left (Result, 8) or Unsigned_64 (Data (I));
      end loop;
      return MAC_Address (Result);
   end Get_MAC;

   ------------
   -- Put_16 --
   ------------

   procedure Put_16
     (Data     : in out Octets;
      At_Index : Index;
      Value    : Unsigned_16)
   is
   begin
      Data (At_Index) := Octet (Shift_Right (Value, 8));
      Data (At_Index + 1) := Octet (Value and 16#FF#);
   end Put_16;

   ------------
   -- Put_32 --
   ------------

   procedure Put_32
     (Data     : in out Octets;
      At_Index : Index;
      Value    : Unsigned_32)
   is
   begin
      for I in Index range 0 .. 3 loop
         Data (At_Index + I) :=
           Octet (Shift_Right (Value, Natural (24 - 8 * I)) and 16#FF#);
      end loop;
   end Put_32;

   --------------
   -- Put_IPv4 --
   --------------

   procedure Put_IPv4
     (Data     : in out Octets;
      At_Index : Index;
      Value    : IPv4_Address)
   is
   begin
      Put_32 (Data, At_Index, Unsigned_32 (Value));
   end Put_IPv4;

   -------------
   -- Put_MAC --
   -------------

   procedure Put_MAC
     (Data     : in out Octets;
      At_Index : Index;
      Value    : MAC_Address)
   is
      V : constant Unsigned_64 := Unsigned_64 (Value);
   begin
      for I in Index range 0 .. 5 loop
         Data (At_Index + I) :=
           Octet (Shift_Right (V, Natural (40 - 8 * I)) and 16#FF#);
      end loop;
   end Put_MAC;

end Net;
