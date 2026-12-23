with Rose.Words;

package Rose.USB.Requests is

   --  The standard requests that setting up a device needs (chapter 9 of
   --  the USB 2.0 specification), as the setup packets of control
   --  transfers to endpoint 0.

   pragma Pure (Rose.USB.Requests);

   type Setup_Packet is
      record
         Request_Type : Rose.Words.Word_8  := 0;
         Request      : Rose.Words.Word_8  := 0;
         Value        : Rose.Words.Word_16 := 0;
         Index        : Rose.Words.Word_16 := 0;
         Length       : Rose.Words.Word_16 := 0;
      end record;
   --  Length is the length of the data stage, which can be 0

   Setup_Length : constant := 8;

   Get_Descriptor_Request    : constant := 6;
   Set_Address_Request       : constant := 5;
   Set_Configuration_Request : constant := 9;

   function Get_Descriptor
     (Kind   : Rose.Words.Word_8;
      Number : Rose.Words.Word_8;
      Length : Rose.Words.Word_16)
      return Setup_Packet;
   --  GET_DESCRIPTOR, for the first Length bytes of a descriptor of the
   --  device (Rose.USB.Descriptors gives the types)

   function Set_Address (Address : Device_Address) return Setup_Packet;
   --  SET_ADDRESS, which the device obeys once the transfer's status
   --  stage is over

   function Set_Configuration
     (Value : Rose.Words.Word_8)
      return Setup_Packet;
   --  SET_CONFIGURATION, with a configuration descriptor's value

   function Is_In (Setup : Setup_Packet) return Boolean;
   --  True if the data stage goes from the device to the host

   function To_Bytes
     (Setup : Setup_Packet)
      return Byte_Array;
   --  Setup's eight bytes, as they go on the bus, little-endian

end Rose.USB.Requests;
