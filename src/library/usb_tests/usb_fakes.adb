with Rose.Words;

with Rose.USB.Descriptors;

package body USB_Fakes is

   use Rose.USB;
   use Rose.Words;

   Keyboard_Device : constant Byte_Array :=
     (18, 1, 0, 1, 0, 0, 0, 8, 16#27#, 16#06#, 1, 0, 0, 0, 1, 4, 11, 1);
   --  QEMU's usb-kbd: 0627:0001, endpoint 0 of 8 bytes

   Stick_Device : constant Byte_Array :=
     (18, 1, 0, 2, 0, 0, 0, 64, 16#F4#, 16#46#, 1, 0, 0, 0, 1, 3, 5, 1);
   --  QEMU's usb-storage: 46f4:0001, endpoint 0 of 64 bytes

   Stick_Configuration : constant Byte_Array :=
     (9, 2, 32, 0, 1, 1, 0, 16#C0#, 50,
      9, 4, 0, 0, 2, 8, 6, 16#50#, 0,
      7, 5, 16#81#, 2, 64, 0, 0,
      7, 5, 16#02#, 2, 64, 0, 0);
   --  Bulk-only mass storage, with SCSI commands, and its two bulk
   --  endpoints

   ----------------------
   -- Control_Transfer --
   ----------------------

   overriding procedure Control_Transfer
     (Controller      : in out Fake_Controller;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Max_Packet_Size : Positive;
      Setup           : Rose.USB.Requests.Setup_Packet;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status)
   is
      pragma Unreferenced (Speed, Max_Packet_Size);
      Port : Natural := 0;

      procedure Send (Bytes : Byte_Array);
      --  Answer with as much of Bytes as Setup asks for

      ----------
      -- Send --
      ----------

      procedure Send (Bytes : Byte_Array) is
         Count : constant Natural :=
                   Natural'Min (Bytes'Length, Natural (Setup.Length));
      begin
         Data (Data'First .. Data'First + Count - 1) :=
           Bytes (Bytes'First .. Bytes'First + Count - 1);
         Length := Count;
         Status := Completed;
      end Send;

   begin
      Controller.Transfers := Controller.Transfers + 1;
      Length := 0;
      Status := Timed_Out;

      for P in Controller.Ports'Range loop
         if Controller.Ports (P) /= Nothing
           and then Controller.Enabled (P)
           and then Controller.Addresses (P) = Address
         then
            Port := P;
         end if;
      end loop;

      if Port = 0 then
         return;
      end if;

      Status := Stalled;

      case Setup.Request is
         when Rose.USB.Requests.Get_Descriptor_Request =>
            case Setup.Value / 256 is
               when Rose.USB.Descriptors.Device_Type =>
                  Send (if Controller.Ports (Port) = Keyboard
                        then Keyboard_Device else Stick_Device);
               when Rose.USB.Descriptors.Configuration_Type =>
                  Send (if Controller.Ports (Port) = Keyboard
                        then Keyboard_Configuration
                        else Stick_Configuration);
               when others =>
                  null;
            end case;

         when Rose.USB.Requests.Set_Address_Request =>
            Controller.Addresses (Port) := Device_Address (Setup.Value);
            Status := Completed;

         when Rose.USB.Requests.Set_Configuration_Request =>
            if not Controller.Refuse_Configuring then
               Controller.Configured (Port) := True;
               Status := Completed;
            end if;

         when others =>
            null;
      end case;
   end Control_Transfer;

   ------------------
   -- Disable_Port --
   ------------------

   overriding procedure Disable_Port
     (Controller : in out Fake_Controller;
      Port       : Positive)
   is
   begin
      Controller.Enabled (Port) := False;
   end Disable_Port;

   ---------------
   -- Read_Port --
   ---------------

   overriding procedure Read_Port
     (Controller : in out Fake_Controller;
      Port       : Positive;
      Connected  : out Boolean;
      Changed    : out Boolean)
   is
   begin
      Connected := Controller.Ports (Port) /= Nothing;
      Changed := Controller.Ports (Port) /= Controller.Last_Seen (Port);
      Controller.Last_Seen (Port) := Controller.Ports (Port);
      if Changed then
         Controller.Enabled (Port) := False;
      end if;
   end Read_Port;

   ----------------
   -- Reset_Port --
   ----------------

   overriding procedure Reset_Port
     (Controller : in out Fake_Controller;
      Port       : Positive;
      Enabled    : out Boolean;
      Speed      : out Rose.USB.Speed_Type)
   is
   begin
      Controller.Last_Seen (Port) := Controller.Ports (Port);
      Controller.Enabled (Port) := Controller.Ports (Port) /= Nothing;
      Controller.Addresses (Port) := Default_Address;
      Controller.Configured (Port) := False;
      Enabled := Controller.Enabled (Port);
      Speed := Full_Speed;
   end Reset_Port;

   ----------
   -- Wait --
   ----------

   overriding procedure Wait
     (Controller   : in out Fake_Controller;
      Milliseconds : Positive)
   is
   begin
      Controller.Waited := Controller.Waited + Milliseconds;
   end Wait;

end USB_Fakes;
