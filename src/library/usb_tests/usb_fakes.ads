with Rose.USB.Controllers;
with Rose.USB.Requests;

package USB_Fakes is

   --  A controller with two root ports, for the tests of Rose.USB on the
   --  host (#1778). A port holds nothing, a keyboard as QEMU's usb-kbd
   --  describes itself, with a HID descriptor between its interface and
   --  its endpoint, or a stick as QEMU's usb-storage does. Each device
   --  answers the standard requests that setting it up makes, at address
   --  0 until it is given its own.

   type Fake_Device is (Nothing, Keyboard, Stick);

   type Port_Array is array (1 .. 2) of Fake_Device;
   type Address_Array is array (1 .. 2) of Rose.USB.Device_Address;
   type Flag_Array is array (1 .. 2) of Boolean;

   type Fake_Controller is
     limited new Rose.USB.Controllers.Controller_Interface with
      record
         Ports              : Port_Array := (others => Nothing);
         Last_Seen          : Port_Array := (others => Nothing);
         --  What each port held at its last read or reset
         Enabled            : Flag_Array := (others => False);
         Addresses          : Address_Array := (others => 0);
         Configured         : Flag_Array := (others => False);
         Refuse_Configuring : Boolean := False;
         --  Stall SET_CONFIGURATION
         Transfers          : Natural := 0;
         Waited             : Natural := 0;
         --  Milliseconds in all
      end record;

   overriding function Port_Count
     (Controller : Fake_Controller)
      return Natural
   is (2);

   overriding procedure Read_Port
     (Controller : in out Fake_Controller;
      Port       : Positive;
      Connected  : out Boolean;
      Changed    : out Boolean);

   overriding procedure Reset_Port
     (Controller : in out Fake_Controller;
      Port       : Positive;
      Enabled    : out Boolean;
      Speed      : out Rose.USB.Speed_Type);

   overriding procedure Disable_Port
     (Controller : in out Fake_Controller;
      Port       : Positive);

   overriding procedure Control_Transfer
     (Controller      : in out Fake_Controller;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Max_Packet_Size : Positive;
      Setup           : Rose.USB.Requests.Setup_Packet;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status);

   overriding procedure Wait
     (Controller   : in out Fake_Controller;
      Milliseconds : Positive);

   Keyboard_Configuration : constant Rose.USB.Byte_Array :=
     (9, 2, 34, 0, 1, 1, 0, 16#A0#, 50,
      9, 4, 0, 0, 1, 3, 1, 1, 0,
      9, 16#21#, 16#11#, 1, 0, 1, 16#22#, 63, 0,
      7, 5, 16#81#, 3, 8, 0, 7);
   --  The configuration, its interface, HID's descriptor and the
   --  interrupt endpoint

end USB_Fakes;
