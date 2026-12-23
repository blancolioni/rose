with Rose.Words;

package Rose.USB.Descriptors is

   --  The standard descriptors that a device sends for GET_DESCRIPTOR
   --  (chapter 9 of the USB 2.0 specification): the device's own, and a
   --  configuration's, which comes with its interfaces and their
   --  endpoints, read from the bytes that the device sent.

   pragma Pure (Rose.USB.Descriptors);

   Device_Type        : constant := 1;
   Configuration_Type : constant := 2;
   Interface_Type     : constant := 4;
   Endpoint_Type      : constant := 5;

   Device_Length        : constant := 18;
   Configuration_Length : constant := 9;
   --  The device descriptor, and a configuration descriptor alone,
   --  without its interfaces and endpoints

   type Device_Descriptor is
      record
         USB_Version         : Rose.Words.Word_16 := 0;
         Class               : Rose.Words.Word_8  := 0;
         Subclass            : Rose.Words.Word_8  := 0;
         Protocol            : Rose.Words.Word_8  := 0;
         Max_Packet_Size     : Rose.Words.Word_8  := 0;
         --  Endpoint 0's
         Vendor              : Rose.Words.Word_16 := 0;
         Product             : Rose.Words.Word_16 := 0;
         Release             : Rose.Words.Word_16 := 0;
         Configuration_Count : Rose.Words.Word_8  := 0;
      end record;

   Max_Endpoints  : constant := 8;
   Max_Interfaces : constant := 8;
   --  What a configuration keeps of each: a keyboard, a mouse or a stick
   --  has one or two interfaces, each with one to three endpoints

   type Endpoint_Descriptor is
      record
         Address         : Rose.Words.Word_8  := 0;
         --  The endpoint's number, and in bit 7 its direction: 1 for IN
         Attributes      : Rose.Words.Word_8  := 0;
         --  Its transfer type, in bits 1 .. 0: 2 for bulk, 3 interrupt
         Max_Packet_Size : Rose.Words.Word_16 := 0;
         Interval        : Rose.Words.Word_8  := 0;
      end record;

   type Endpoint_Array is
     array (1 .. Max_Endpoints) of Endpoint_Descriptor;

   type Interface_Descriptor is
      record
         Number         : Rose.Words.Word_8 := 0;
         Alternate      : Rose.Words.Word_8 := 0;
         Class          : Rose.Words.Word_8 := 0;
         Subclass       : Rose.Words.Word_8 := 0;
         Protocol       : Rose.Words.Word_8 := 0;
         Endpoint_Count : Natural := 0;
         Endpoints      : Endpoint_Array;
      end record;

   type Interface_Array is
     array (1 .. Max_Interfaces) of Interface_Descriptor;

   type Configuration_Descriptor is
      record
         Total_Length    : Rose.Words.Word_16 := 0;
         Value           : Rose.Words.Word_8  := 0;
         --  What SET_CONFIGURATION takes
         Attributes      : Rose.Words.Word_8  := 0;
         Max_Power       : Rose.Words.Word_8  := 0;
         Interface_Count : Natural := 0;
         Interfaces      : Interface_Array;
      end record;

   procedure Read_Device
     (Bytes  : Byte_Array;
      Device : out Device_Descriptor;
      Valid  : out Boolean);
   --  Read the device descriptor at the start of Bytes. Valid is False if
   --  Bytes doesn't start with one, whole.

   function Total_Length (Bytes : Byte_Array) return Natural;
   --  The length of the whole configuration, with its interfaces and
   --  endpoints, whose configuration descriptor is at the start of Bytes,
   --  or 0 if Bytes doesn't start with one

   procedure Read_Configuration
     (Bytes         : Byte_Array;
      Configuration : out Configuration_Descriptor;
      Valid         : out Boolean);
   --  Read the configuration at the start of Bytes, with its interfaces,
   --  and their endpoints, each with the interface before it. Other
   --  descriptors, such as HID's, are skipped, and so are interfaces and
   --  endpoints beyond Max_Interfaces and Max_Endpoints. Valid is False if
   --  Bytes doesn't start with a configuration descriptor, or a
   --  descriptor in it is too short or runs past its end.

   function Summary
     (Device        : Device_Descriptor;
      Configuration : Configuration_Descriptor;
      Speed         : Speed_Type)
      return String;
   --  One line about a device, which the controller processes write on
   --  the console, and the tests look for, so its form stays as it is:
   --
   --    device 0627:0001 class 0 (full speed), 1 interface: class 3
   --    subclass 1 protocol 1
   --
   --  on one line. The ids are in hexadecimal and the classes in
   --  decimal. Only the interfaces' first alternate settings are listed,
   --  separated by "; ".

end Rose.USB.Descriptors;
