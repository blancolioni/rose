with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Init_Capabilities;
with Rose.Words;

package Rose.Devices.Port_IO is

   function Port_In_8
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8 := 0)
      return Rose.Words.Word_8;

   function Port_In_16
     (Port  : Rose.Capabilities.Capability)
      return Rose.Words.Word_16;

   function Port_In_32
     (Port  : Rose.Capabilities.Capability)
      return Rose.Words.Word_32;

   function Port_In_16
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8)
      return Rose.Words.Word_16;
   --  Read the 16 bits at Offset in Port's range (#295)

   function Port_In_32
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8)
      return Rose.Words.Word_32;
   --  Read the 32 bits at Offset in Port's range (#295)

   procedure Port_Out_8
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_8);

   procedure Port_Out_16
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_16);

   procedure Port_Out_32
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_32);

   procedure Port_Out_8
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_8);

   procedure Port_Out_16
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_16);

   procedure Port_Out_32
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_32);

   type Word_8_Data_Record is
      record
         Offset : Rose.Words.Word_8;
         Data   : Rose.Words.Word_8;
      end record;

   type Word_8_Data_Array is
     array (Positive range <>) of Word_8_Data_Record;

   procedure Port_Out_8
     (Port : Rose.Capabilities.Capability;
      Data : Word_8_Data_Array);

   type Word_16_Array is
     array (Positive range <>) of Rose.Words.Word_16;

   procedure Port_Out_16
     (Port : Rose.Capabilities.Capability;
      Data : Word_16_Array);
   --  Write each element of Data to Port, sixteen per invocation.

   procedure Port_In_16
     (Port : Rose.Capabilities.Capability;
      Data : out Word_16_Array);
   --  Fill Data from Port, sixteen per invocation.

   Max_Block_Bytes : constant := Rose.Init_Capabilities.Port_Block_Bytes;

   procedure Port_In_16_Block
     (Port   : Rose.Capabilities.Capability;
      Buffer : System.Address;
      Bytes  : System.Storage_Elements.Storage_Count);
   --  Fill Bytes at Buffer from the 16-bit Port, which the kernel does
   --  with rep insw, in invocations of up to Max_Block_Bytes (#205).

   procedure Port_Out_16_Block
     (Port   : Rose.Capabilities.Capability;
      Buffer : System.Address;
      Bytes  : System.Storage_Elements.Storage_Count);
   --  Write Bytes from Buffer to the 16-bit Port, with rep outsw.

end Rose.Devices.Port_IO;
