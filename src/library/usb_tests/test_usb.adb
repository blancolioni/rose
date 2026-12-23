with Ada.Command_Line;
with Ada.Text_IO;

with Rose.Words;

with Rose.USB.Descriptors;
with Rose.USB.Enumeration;

with USB_Fakes;

--  The tests of Rose.USB, the controller processes' library (#1778), on
--  the host: reading descriptors, and setting up the devices on a fake
--  controller's ports as they are plugged in and out.

procedure Test_USB is

   use Rose.USB;
   use Rose.USB.Enumeration;
   use type Rose.Words.Word_8;
   use type Rose.Words.Word_16;
   use type USB_Fakes.Address_Array;

   Failures : Natural := 0;

   procedure Check (Name : String; Passed : Boolean);
   --  Say whether the check called Name passed, and count it if not

   procedure Check_Text (Name : String; Found, Expected : String);
   --  Check that Found is Expected, and show both if not

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Passed : Boolean) is
   begin
      Ada.Text_IO.Put_Line
        ("usb test: " & Name & ": " & (if Passed then "ok" else "FAIL"));
      if not Passed then
         Failures := Failures + 1;
      end if;
   end Check;

   ----------------
   -- Check_Text --
   ----------------

   procedure Check_Text (Name : String; Found, Expected : String) is
   begin
      Check (Name, Found = Expected);
      if Found /= Expected then
         Ada.Text_IO.Put_Line ("  found:    " & Found);
         Ada.Text_IO.Put_Line ("  expected: " & Expected);
      end if;
   end Check_Text;

   Controller : USB_Fakes.Fake_Controller;
   Pool       : Address_Pool := Empty_Pool;
   Devices    : array (1 .. 2) of Device_Record;
   Event      : Port_Event;
   Result     : Setup_Result;

begin

   --  The descriptors on their own

   declare
      Configuration : Rose.USB.Descriptors.Configuration_Descriptor;
      Valid         : Boolean;
   begin
      Check ("a configuration's total length",
             Rose.USB.Descriptors.Total_Length
               (USB_Fakes.Keyboard_Configuration) = 34);
      Rose.USB.Descriptors.Read_Configuration
        (USB_Fakes.Keyboard_Configuration, Configuration, Valid);
      Check ("HID's descriptor is skipped",
             Valid
             and then Configuration.Interface_Count = 1
             and then Configuration.Interfaces (1).Endpoint_Count = 1
             and then Configuration.Interfaces (1).Endpoints (1).Address
                        = 16#81#);
      Rose.USB.Descriptors.Read_Configuration
        (USB_Fakes.Keyboard_Configuration (1 .. 30), Configuration, Valid);
      Check ("a descriptor cut short is refused", not Valid);
      Check ("no configuration in a device descriptor",
             Rose.USB.Descriptors.Total_Length
               ((18, 1, 0, 2, 0, 0, 0, 64, 0, 0)) = 0);
   end;

   --  Nothing plugged in

   for Port in 1 .. 2 loop
      Poll_Port (Controller, Port, Pool, Devices (Port), Event, Result);
      Check ("an empty port has no event", Event = No_Change);
   end loop;

   --  A keyboard and a stick

   Controller.Ports := (USB_Fakes.Keyboard, USB_Fakes.Stick);
   for Port in 1 .. 2 loop
      Poll_Port (Controller, Port, Pool, Devices (Port), Event, Result);
      Check ("port" & Integer'Image (Port) & "'s device is set up",
             Event = Attached and then Devices (Port).Present
             and then Controller.Configured (Port));
   end loop;

   Check ("each has an address of its own",
          Devices (1).Address = 1 and then Devices (2).Address = 2
          and then Controller.Addresses = (1, 2));
   Check ("endpoint 0's packet size",
          Devices (1).Max_Packet_Size = 8
          and then Devices (2).Max_Packet_Size = 64);
   Check_Text ("the keyboard's summary", Summary (Devices (1)),
               "device 0627:0001 class 0 (full speed), 1 interface: "
               & "class 3 subclass 1 protocol 1");
   Check_Text ("the stick's summary", Summary (Devices (2)),
               "device 46f4:0001 class 0 (full speed), 1 interface: "
               & "class 8 subclass 6 protocol 80");

   declare
      Before : constant Natural := Controller.Transfers;
   begin
      Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
      Check ("a device that stays is left alone",
             Event = No_Change and then Controller.Transfers = Before);
   end;

   --  The keyboard is unplugged, and its address is free again

   Controller.Ports (1) := USB_Fakes.Nothing;
   Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
   Check ("an unplugged device is forgotten",
          Event = Detached and then not Devices (1).Present);

   --  A stick that refuses its configuration is tried once, until it is
   --  plugged in again

   Controller.Refuse_Configuring := True;
   Controller.Ports (1) := USB_Fakes.Stick;
   Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
   Check ("a refused configuration fails",
          Event = Not_Attached and then Result = Configuration_Refused
          and then not Devices (1).Present
          and then not Controller.Enabled (1));
   Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
   Check ("and isn't tried again", Event = No_Change);

   Controller.Refuse_Configuring := False;
   Controller.Ports (1) := USB_Fakes.Nothing;
   Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
   Controller.Ports (1) := USB_Fakes.Keyboard;
   Poll_Port (Controller, 1, Pool, Devices (1), Event, Result);
   Check ("a device plugged in again is set up at the lowest free address",
          Event = Attached and then Devices (1).Address = 1);

   --  One device swapped for another between two polls

   Controller.Ports (2) := USB_Fakes.Keyboard;
   Poll_Port (Controller, 2, Pool, Devices (2), Event, Result);
   Check ("a device swapped between polls is forgotten", Event = Detached);
   Poll_Port (Controller, 2, Pool, Devices (2), Event, Result);
   Check ("and the new one set up at the next",
          Event = Attached
          and then Devices (2).Device.Vendor = 16#0627#);

   if Failures > 0 then
      Ada.Text_IO.Put_Line
        ("usb test:" & Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_USB;
