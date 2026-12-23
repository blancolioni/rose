with Rose.USB.Controllers;
with Rose.USB.Descriptors;

package Rose.USB.Enumeration is

   --  Setting up the device on a root port (#1778): reset the port, read
   --  the device's descriptor, give it an address of its own, read its
   --  first configuration and set it. A controller process polls each of
   --  its root ports with Poll_Port, which does this when a device is
   --  plugged in, and forgets the device when it is unplugged. Hubs, and
   --  the devices behind them, are #1783.

   pragma Pure (Rose.USB.Enumeration);

   Max_Configuration_Length : constant := 512;
   --  The most of a configuration that is read. The interfaces and
   --  endpoints of a longer one that come after are left out.

   type Device_Record is
      record
         Present         : Boolean := False;
         --  The device is set up, and these fields describe it
         Failed          : Boolean := False;
         --  A device is plugged in that couldn't be set up. It isn't
         --  tried again until it is unplugged or another is plugged in.
         Address         : Device_Address := Default_Address;
         Speed           : Speed_Type := Full_Speed;
         Max_Packet_Size : Positive := 8;
         --  Endpoint 0's
         Device          : Rose.USB.Descriptors.Device_Descriptor;
         Configuration   : Rose.USB.Descriptors.Configuration_Descriptor;
      end record;

   type Address_Pool is private;
   --  The addresses of one bus

   Empty_Pool : constant Address_Pool;
   --  Every address free, as at the start, and after a restore, which
   --  resets every device

   type Setup_Result is
     (Configured,
      Not_Enabled,
      No_Device_Descriptor,
      No_Address,
      Address_Refused,
      No_Configuration,
      Configuration_Refused);

   function Result_Text (Result : Setup_Result) return String;
   --  What went wrong, for the console: "the port did not enable", and
   --  so on

   procedure Set_Up_Device
     (Controller : in out Rose.USB.Controllers.Controller_Interface'Class;
      Port       : Positive;
      Pool       : in out Address_Pool;
      Device     : out Device_Record;
      Result     : out Setup_Result);
   --  Set up the device plugged in to Port, with an address from Pool.
   --  If Result is Configured, Device describes it and Device.Present is
   --  True; if not, the port is disabled, and the address is back in
   --  Pool.

   type Port_Event is (No_Change, Attached, Not_Attached, Detached);
   --  What Poll_Port found: a device set up, one that couldn't be, which
   --  Result says why, or a device gone

   procedure Poll_Port
     (Controller : in out Rose.USB.Controllers.Controller_Interface'Class;
      Port       : Positive;
      Pool       : in out Address_Pool;
      Device     : in out Device_Record;
      Event      : out Port_Event;
      Result     : out Setup_Result);
   --  Read Port, whose device Device describes. A device that is gone,
   --  or changed for another, is forgotten, and its address is back in
   --  Pool: the device that replaced it is set up at the next poll. A
   --  device plugged in is set up.

   function Summary (Device : Device_Record) return String;
   --  Rose.USB.Descriptors.Summary of a device that is set up

private

   type Address_Map is array (Device_Address range 1 .. 127) of Boolean;

   type Address_Pool is
      record
         Used : Address_Map := (others => False);
      end record;

   Empty_Pool : constant Address_Pool := (Used => (others => False));

end Rose.USB.Enumeration;
