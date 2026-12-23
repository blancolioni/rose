package body Rose.USB.Requests is

   use Rose.Words;

   Device_To_Host : constant Word_8 := 16#80#;
   --  The direction bit of Request_Type. The rest is 0 for a standard
   --  request to the device.

   --------------------
   -- Get_Descriptor --
   --------------------

   function Get_Descriptor
     (Kind   : Rose.Words.Word_8;
      Number : Rose.Words.Word_8;
      Length : Rose.Words.Word_16)
      return Setup_Packet
   is
   begin
      return (Request_Type => Device_To_Host,
              Request      => Get_Descriptor_Request,
              Value        => Word_16 (Kind) * 256
                                + Word_16 (Number),
              Index        => 0,
              Length       => Length);
   end Get_Descriptor;

   -----------
   -- Is_In --
   -----------

   function Is_In (Setup : Setup_Packet) return Boolean is
   begin
      return (Setup.Request_Type and Device_To_Host) /= 0;
   end Is_In;

   -----------------
   -- Set_Address --
   -----------------

   function Set_Address (Address : Device_Address) return Setup_Packet is
   begin
      return (Request_Type => 0,
              Request      => Set_Address_Request,
              Value        => Word_16 (Address),
              Index        => 0,
              Length       => 0);
   end Set_Address;

   -----------------------
   -- Set_Configuration --
   -----------------------

   function Set_Configuration
     (Value : Rose.Words.Word_8)
      return Setup_Packet
   is
   begin
      return (Request_Type => 0,
              Request      => Set_Configuration_Request,
              Value        => Word_16 (Value),
              Index        => 0,
              Length       => 0);
   end Set_Configuration;

   --------------
   -- To_Bytes --
   --------------

   function To_Bytes
     (Setup : Setup_Packet)
      return Byte_Array
   is
   begin
      return (1 => Setup.Request_Type,
              2 => Setup.Request,
              3 => Word_8 (Setup.Value mod 256),
              4 => Word_8 (Setup.Value / 256),
              5 => Word_8 (Setup.Index mod 256),
              6 => Word_8 (Setup.Index / 256),
              7 => Word_8 (Setup.Length mod 256),
              8 => Word_8 (Setup.Length / 256));
   end To_Bytes;

end Rose.USB.Requests;
