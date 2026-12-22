with Rose.Words;

with Rose.USB.Requests;

package body Rose.USB.Enumeration is

   use Rose.Words;
   use Rose.USB.Descriptors;

   Address_Recovery : constant := 10;
   --  Milliseconds to wait after SET_ADDRESS before using the address.
   --  The device has 2 (USB 2.0, 9.2.6.3), and the timer counts in tens.

   procedure Allocate
     (Pool    : in out Address_Pool;
      Address : out Device_Address;
      Found   : out Boolean);
   --  Take the lowest free address in Pool

   procedure Free
     (Pool    : in out Address_Pool;
      Address : Device_Address);
   --  Put Address back in Pool

   --------------
   -- Allocate --
   --------------

   procedure Allocate
     (Pool    : in out Address_Pool;
      Address : out Device_Address;
      Found   : out Boolean)
   is
   begin
      for A in Pool.Used'Range loop
         if not Pool.Used (A) then
            Pool.Used (A) := True;
            Address := A;
            Found := True;
            return;
         end if;
      end loop;

      Address := Default_Address;
      Found := False;
   end Allocate;

   ----------
   -- Free --
   ----------

   procedure Free
     (Pool    : in out Address_Pool;
      Address : Device_Address)
   is
   begin
      if Address /= Default_Address then
         Pool.Used (Address) := False;
      end if;
   end Free;

   ---------------
   -- Poll_Port --
   ---------------

   procedure Poll_Port
     (Controller : in out Rose.USB.Controllers.Controller_Interface'Class;
      Port       : Positive;
      Pool       : in out Address_Pool;
      Device     : in out Device_Record;
      Event      : out Port_Event;
      Result     : out Setup_Result)
   is
      Connected, Changed : Boolean;
   begin
      Event := No_Change;
      Result := Configured;

      Controller.Read_Port (Port, Connected, Changed);

      if Device.Present and then (Changed or else not Connected) then
         Free (Pool, Device.Address);
         Device := (others => <>);
         Event := Detached;
         return;
      end if;

      if Changed or else not Connected then
         Device.Failed := False;
      end if;

      if Connected and then not Device.Present and then not Device.Failed
      then
         Set_Up_Device (Controller, Port, Pool, Device, Result);
         if Result = Configured then
            Event := Attached;
         else
            Device.Failed := True;
            Event := Not_Attached;
         end if;
      end if;
   end Poll_Port;

   -----------------
   -- Result_Text --
   -----------------

   function Result_Text (Result : Setup_Result) return String is
   begin
      case Result is
         when Configured =>
            return "configured";
         when Not_Enabled =>
            return "the port did not enable";
         when No_Device_Descriptor =>
            return "no device descriptor";
         when No_Address =>
            return "no address left";
         when Address_Refused =>
            return "SET_ADDRESS failed";
         when No_Configuration =>
            return "no configuration descriptor";
         when Configuration_Refused =>
            return "SET_CONFIGURATION failed";
      end case;
   end Result_Text;

   -------------------
   -- Set_Up_Device --
   -------------------

   procedure Set_Up_Device
     (Controller : in out Rose.USB.Controllers.Controller_Interface'Class;
      Port       : Positive;
      Pool       : in out Address_Pool;
      Device     : out Device_Record;
      Result     : out Setup_Result)
   is
      Buffer  : Byte_Array (1 .. Max_Configuration_Length) :=
                  (others => 0);
      Nothing : Byte_Array (1 .. 0) := (others => 0);
      Enabled : Boolean;
      Speed   : Speed_Type;
      Found   : Boolean;
      Valid   : Boolean;
      Address : Device_Address;

      procedure Get
        (Setup   : Rose.USB.Requests.Setup_Packet;
         Target  : Device_Address;
         Data    : in out Byte_Array;
         Success : out Boolean);
      --  Make the control transfer Setup to the device at Target,
      --  and say whether it moved every byte that it asked for

      procedure Give_Up (Reason : Setup_Result);
      --  Free the device's address, if it has one, disable the port, and
      --  fail with Reason

      ---------
      -- Get --
      ---------

      procedure Get
        (Setup   : Rose.USB.Requests.Setup_Packet;
         Target  : Device_Address;
         Data    : in out Byte_Array;
         Success : out Boolean)
      is
         Length : Natural;
         Status : Transfer_Status;
      begin
         Controller.Control_Transfer
           (Address         => Target,
            Speed           => Device.Speed,
            Max_Packet_Size => Device.Max_Packet_Size,
            Setup           => Setup,
            Data            => Data,
            Length          => Length,
            Status          => Status);
         Success := Status = Completed
           and then Length = Natural (Setup.Length);
      end Get;

      -------------
      -- Give_Up --
      -------------

      procedure Give_Up (Reason : Setup_Result) is
      begin
         Free (Pool, Device.Address);
         Controller.Disable_Port (Port);
         Device := (others => <>);
         Result := Reason;
      end Give_Up;

   begin
      Device := (others => <>);

      Controller.Reset_Port (Port, Enabled, Speed);
      if not Enabled then
         Result := Not_Enabled;
         return;
      end if;

      Device.Speed := Speed;

      --  The first eight bytes of the device descriptor end with
      --  endpoint 0's packet size, which is 8 until then, the least that
      --  a device can have.

      Get (Rose.USB.Requests.Get_Descriptor (Device_Type, 0, 8),
           Default_Address, Buffer (1 .. 8), Valid);
      if not Valid
        or else Buffer (2) /= Device_Type
        or else Buffer (8) not in 8 | 16 | 32 | 64
      then
         Give_Up (No_Device_Descriptor);
         return;
      end if;

      Device.Max_Packet_Size := Positive (Buffer (8));

      Allocate (Pool, Address, Found);
      if not Found then
         Give_Up (No_Address);
         return;
      end if;

      Get (Rose.USB.Requests.Set_Address (Address),
           Default_Address, Nothing, Valid);
      if not Valid then
         Free (Pool, Address);
         Give_Up (Address_Refused);
         return;
      end if;

      Device.Address := Address;
      Controller.Wait (Address_Recovery);

      Get (Rose.USB.Requests.Get_Descriptor (Device_Type, 0, Device_Length),
           Device.Address, Buffer (1 .. Device_Length), Valid);
      if Valid then
         Read_Device (Buffer (1 .. Device_Length), Device.Device, Valid);
      end if;

      if not Valid then
         Give_Up (No_Device_Descriptor);
         return;
      end if;

      --  The configuration descriptor alone gives the length of the whole
      --  configuration, with its interfaces and endpoints.

      Get (Rose.USB.Requests.Get_Descriptor
             (Configuration_Type, 0, Configuration_Length),
           Device.Address, Buffer (1 .. Configuration_Length), Valid);

      declare
         Length : constant Natural :=
                    (if Valid
                     then Natural'Min
                       (Total_Length (Buffer (1 .. Configuration_Length)),
                        Max_Configuration_Length)
                     else 0);
      begin
         if Length = 0 then
            Give_Up (No_Configuration);
            return;
         end if;

         Get (Rose.USB.Requests.Get_Descriptor
                (Configuration_Type, 0, Word_16 (Length)),
              Device.Address, Buffer (1 .. Length), Valid);
         if Valid then
            Read_Configuration
              (Buffer (1 .. Length), Device.Configuration, Valid);
         end if;
      end;

      if not Valid then
         Give_Up (No_Configuration);
         return;
      end if;

      Get (Rose.USB.Requests.Set_Configuration (Device.Configuration.Value),
           Device.Address, Nothing, Valid);
      if not Valid then
         Give_Up (Configuration_Refused);
         return;
      end if;

      Device.Present := True;
      Result := Configured;
   end Set_Up_Device;

   -------------
   -- Summary --
   -------------

   function Summary (Device : Device_Record) return String is
   begin
      return Rose.USB.Descriptors.Summary
        (Device.Device, Device.Configuration, Device.Speed);
   end Summary;

end Rose.USB.Enumeration;
