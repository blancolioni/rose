with Rose.USB.Requests;

package Rose.USB.Controllers is

   --  What setting up a device needs of its controller (#1778): the root
   --  hub's ports, control transfers to endpoint 0, and a way to wait.
   --  Each controller process provides it for its own kind of controller,
   --  UHCI now, and OHCI and EHCI later (ADR 0070, section 1).

   pragma Pure (Rose.USB.Controllers);

   type Controller_Interface is limited interface;

   function Port_Count
     (Controller : Controller_Interface)
      return Natural
      is abstract;
   --  The root hub's ports, numbered from 1

   procedure Read_Port
     (Controller : in out Controller_Interface;
      Port       : Positive;
      Connected  : out Boolean;
      Changed    : out Boolean)
   is abstract;
   --  Connected is True if a device is plugged in to Port. Changed is
   --  True if that has changed since the last Read_Port or Reset_Port of
   --  Port, which clear it: a device that was unplugged and another
   --  plugged in between two reads is Connected and Changed.

   procedure Reset_Port
     (Controller : in out Controller_Interface;
      Port       : Positive;
      Enabled    : out Boolean;
      Speed      : out Speed_Type)
   is abstract;
   --  Reset Port, enable it, and wait for the device to recover from the
   --  reset, so that it answers at Default_Address. Enabled is False if
   --  the port won't enable, as when the device was unplugged meanwhile.

   procedure Disable_Port
     (Controller : in out Controller_Interface;
      Port       : Positive)
   is abstract;
   --  Disable Port, so that its device sees no more traffic

   procedure Control_Transfer
     (Controller      : in out Controller_Interface;
      Address         : Device_Address;
      Speed           : Speed_Type;
      Max_Packet_Size : Positive;
      Setup           : Rose.USB.Requests.Setup_Packet;
      Data            : in out Byte_Array;
      Length          : out Natural;
      Status          : out Transfer_Status)
   is abstract;
   --  Make a control transfer to endpoint 0 of the device at Address:
   --  Setup, then a data stage of up to Setup.Length bytes, into Data if
   --  it is a request for data and from Data if not, and the status
   --  stage. Max_Packet_Size is endpoint 0's. Length is how many bytes
   --  the data stage moved, which a device can make fewer than asked.
   --  Data must be at least Setup.Length long.

   procedure Wait
     (Controller   : in out Controller_Interface;
      Milliseconds : Positive)
   is abstract;
   --  Wait at least Milliseconds

end Rose.USB.Controllers;
