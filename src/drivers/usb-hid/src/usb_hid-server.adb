with Ada.Streams;
with Ada.Text_IO;
with Interfaces;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Keyboard_Layouts;
with Rose.Keys;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Devices.Input_Listener.Client;
with Rose.Interfaces.Devices.Input_Sources.Client;
with Rose.Interfaces.Devices.Usb_Device.Client;
with Rose.Interfaces.Devices.Usb_Offers.Client;
with Rose.Interfaces.Devices.Usb_Registry.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;
with Rose.Interfaces.Time.Timer.Client;

package body USB_HID.Server is

   use Ada.Streams;
   use type Interfaces.Integer_32;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;
   use type Rose.Words.Word_8;
   use type Rose.Words.Word_32;

   package Device_Client renames Rose.Interfaces.Devices.Usb_Device.Client;
   package Listener_Client renames
     Rose.Interfaces.Devices.Input_Listener.Client;
   package Offers_Client renames Rose.Interfaces.Devices.Usb_Offers.Client;

   --  usb-hid registers two handlers with usb, the boot keyboard's and
   --  the boot mouse's, once its launch call has completed, and takes
   --  its offers when their signal comes: usb never calls a class
   --  process (#2012). It reads each device's reports when the
   --  controller signals, and pushes keys and movement to the device's
   --  source in input, which never calls it (#1779).

   type Kind_Type is (Keyboard, Mouse);

   subtype Boot_Report is Stream_Element_Array (1 .. 8);
   --  A boot keyboard's report: the modifiers' bits, a reserved byte,
   --  and the usages of up to six keys that are down (HID 1.11,
   --  appendix B.1)

   type Milliseconds is range 0 .. 2 ** 62;

   type Device_State is
      record
         Used       : Boolean := False;
         Fresh      : Boolean := False;
         --  Taken, and not yet set up
         Handler    : Positive := 1;
         Key        : Rose.Words.Word_32 := 0;
         --  The handler that took it, and the key it was offered with
         Kind       : Kind_Type := Keyboard;
         Vendor     : Natural := 0;
         Product    : Natural := 0;
         Endpoint   : Natural := 0;
         --  The interrupt IN endpoint, once it is polled
         Has_Source : Boolean := False;
         --  Its source in input has been added, and not yet released
         Previous   : Boot_Report := (others => 0);
         --  A keyboard's last report
         Layout     : Rose.Keyboard_Layouts.Keyboard_State;
         --  A keyboard's modifiers and dead key
         Repeat_Key : Rose.Keyboard_Layouts.Key_Position := 0;
         Repeat_At  : Milliseconds := 0;
         --  The key to repeat, the last pressed that is still down, or 0,
         --  and when it next repeats
         Traced     : Natural := 0;
         --  The reports said on the console, with self-tests
         Restored   : Boolean := False;
         --  It was held at the checkpoint, so it is gone with the
         --  restore, which needs no word on the console (#2056)
         Again      : Boolean := False;
         --  It is one of those, offered again after the restore
      end record;

   Max_Devices : constant := 8;
   type Device_Index is range 1 .. Max_Devices;

   type Known_Device is
      record
         Used    : Boolean := False;
         Kind    : Kind_Type := Keyboard;
         Vendor  : Natural := 0;
         Product : Natural := 0;
      end record;

   type Known_Array is array (Device_Index) of Known_Device;

   Returning : Known_Array;
   --  The devices held at the checkpoint that usb has not offered again
   --  since the restore. One that is offered again is taken without a
   --  word on the console: the user saw it come before (#2056).

   type Device_Array is array (Device_Index) of Device_State;
   type Client_Array is
     array (Device_Index) of Device_Client.Usb_Device_Client;
   type Listener_Array is
     array (Device_Index) of Listener_Client.Input_Listener_Client;

   Devices   : Device_Array;
   Clients   : Client_Array;
   Listeners : Listener_Array;

   Max_Handlers : constant := 2;
   type Handler_Array is
     array (1 .. Max_Handlers) of Offers_Client.Usb_Offers_Client;

   Handlers      : Handler_Array;
   Handler_Total : Natural := 0;

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restorable_Object);
   --  Every device has been reset, and usb tells of each as gone and
   --  then offered again: stop every repeat now, since the timer has
   --  forgotten its timers, and take usb's events.

   Context        : aliased Rose.Server.Server_Context;
   The_Restorable : aliased Restorable_Object;

   Registry : Rose.Interfaces.Devices.Usb_Registry.Client
     .Usb_Registry_Client;
   Sources  : Rose.Interfaces.Devices.Input_Sources.Client
     .Input_Sources_Client;
   Timer    : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Registered  : Boolean := False;
   Has_Console : Boolean := False;
   Tracing     : Boolean := False;
   --  self-tests is on the kernel's command line: say what the first
   --  keys and mouse reports are, for scripts/test-boot

   Work_Bit   : constant := 8;
   Offers_Bit : constant := 9;
   Report_Bit : constant := 10;
   Repeat_Bit : constant := 11;
   --  Registering and setting up devices; usb has events for a handler;
   --  a device has sent reports; the repeat's timer has fired

   Work_Signal   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Offers_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Report_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Repeat_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;

   Repeat_Delay    : constant Milliseconds := 500;
   Repeat_Interval : constant Milliseconds := 92;
   --  A key held down repeats after half a second, then about eleven
   --  times a second: the typematic rate that a PS/2 keyboard has after
   --  a reset, which ps2 leaves it at

   Timer_Armed : Boolean := False;
   Timer_Due   : Milliseconds := 0;
   --  A timer is set for the repeats, which fires at Timer_Due. Earlier
   --  timers may still fire too, and find nothing due.

   Milliseconds_Per_Tick : constant := 10;
   --  The kernel's tick (get-ticks)

   Max_Traced : constant := 6;
   --  The mouse reports said on the console, with self-tests

   No_Data : constant Stream_Element_Array (1 .. 0) := (others => 0);

   procedure Accept_Offer
     (Handler  : Positive;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural);
   --  Take the interface Key that Handler was offered, if it is a boot
   --  keyboard or mouse and there is room, and raise the work signal to
   --  set it up, or decline it

   procedure Arm_Repeat;
   --  Set a timer for the next repeat that is due, unless one is set for
   --  then or earlier, or nothing repeats

   procedure Drop
     (Index          : Device_Index;
      Release_Device : Boolean);
   --  Forget the device in Index: release its source, which lets go of
   --  its buttons in input, and stop its repeat. Release_Device: give up
   --  the interface as well, which hasn't gone.

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural)
      return Natural;
   --  The address of the first interrupt IN endpoint of interface
   --  Number, first alternate setting, in the bytes of a configuration,
   --  or 0 if there is none

   function Has_Argument (Name : String) return Boolean;
   --  Whether the kernel's command line has the word Name

   function Hex (Value : Natural; Width : Positive) return String;
   --  Value in hexadecimal, in Width digits

   function Image (N : Interfaces.Integer_32) return String;
   --  N without a leading space

   procedure Keyboard_Report
     (Index  : Device_Index;
      Report : Stream_Element_Array);
   --  A keyboard's report: send the keys pressed and released since the
   --  last one through the layout to its source

   procedure Mouse_Report
     (Index  : Device_Index;
      Report : Stream_Element_Array);
   --  A mouse's report: send its movement, wheel and buttons to its
   --  source

   function Name (Index : Device_Index) return String;
   --  "keyboard VVVV:PPPP" or "mouse VVVV:PPPP", for the console

   function Now return Milliseconds;
   --  The time since the kernel started

   procedure On_Offers;
   --  Take each handler's events from usb: offers and removals

   procedure On_Repeat;
   --  Repeat each key that is due, and set the timer for the next

   procedure On_Reports;
   --  Take every device's reports

   procedure On_Work;
   --  Register the handlers, the first time, and set up the devices
   --  taken since the last time

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability);
   --  Invoke the signal cap Signal, which never waits

   procedure Register (Protocol : Natural);
   --  Register a handler with usb for class 3, subclass 1 (boot) and
   --  Protocol, with Offers_Signal

   procedure Send_Key
     (Index    : Device_Index;
      Position : Rose.Keyboard_Layouts.Key_Position;
      Pressed  : Boolean);
   --  Run the key at Position through the layout with keyboard Index's
   --  state, and send what it gives to its source

   procedure Set_Up (Index : Device_Index);
   --  Put the device in Index in the boot protocol, find its interrupt
   --  IN endpoint, add its source to input and poll the endpoint

   function Signed (Value : Stream_Element) return Interfaces.Integer_32
   is (if Value >= 128
       then Interfaces.Integer_32 (Value) - 256
       else Interfaces.Integer_32 (Value));
   --  A report's byte as a signed 8-bit number

   ------------------
   -- Accept_Offer --
   ------------------

   procedure Accept_Offer
     (Handler  : Positive;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural)
   is
      Kind : Kind_Type;
   begin
      if Class = 3 and then Subclass = 1 and then Protocol = 1 then
         Kind := Keyboard;
      elsif Class = 3 and then Subclass = 1 and then Protocol = 2 then
         Kind := Mouse;
      else
         Handlers (Handler).Decline (Key);
         return;
      end if;

      for I in Devices'Range loop
         if not Devices (I).Used then
            declare
               Device : Rose.Interfaces.Devices.Usb_Device
                 .Usb_Device_Object'Class :=
                   Handlers (Handler).Get_Device (Key);
            begin
               Device_Client.Open (Clients (I), Device.Usb_Device_Cap);
            end;

            begin
               Handlers (Handler).Take (Key);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Device_Client.Close (Clients (I));
                  raise;
            end;

            Devices (I) := (Used    => True,
                            Fresh   => True,
                            Handler => Handler,
                            Key     => Key,
                            Kind    => Kind,
                            Vendor  => Vendor,
                            Product => Product,
                            others  => <>);

            for Known of Returning loop
               if Known.Used and then Known.Kind = Kind
                 and then Known.Vendor = Vendor
                 and then Known.Product = Product
               then
                  Known.Used := False;
                  Devices (I).Again := True;
                  exit;
               end if;
            end loop;

            Raise_Signal (Work_Signal);
            return;
         end if;
      end loop;

      Handlers (Handler).Decline (Key);
      Put_Line ("usb-hid: no room for another device: declined "
                & Hex (Vendor, 4) & ":" & Hex (Product, 4));
   end Accept_Offer;

   ----------------
   -- Arm_Repeat --
   ----------------

   procedure Arm_Repeat is
      Next  : Milliseconds := Milliseconds'Last;
      Found : Boolean := False;
   begin
      for Device of Devices loop
         if Device.Used and then Device.Repeat_Key /= 0 then
            Next := Milliseconds'Min (Next, Device.Repeat_At);
            Found := True;
         end if;
      end loop;

      if not Found or else (Timer_Armed and then Timer_Due <= Next) then
         return;
      end if;

      declare
         Start : constant Milliseconds := Now;
         Wait  : constant Milliseconds :=
                   (if Next > Start
                    then ((Next - Start) / Milliseconds_Per_Tick + 1)
                    * Milliseconds_Per_Tick
                    else Milliseconds_Per_Tick);
         --  timer counts whole ticks and rounds down, so the wait is
         --  rounded up: a timer that fired before Timer_Due would find
         --  nothing due, and the repeats would stop.

         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                    Timer.Set_Timer (Rose.Words.Word (Wait), Repeat_Signal);
      begin

         --  The handle would only cancel the timer, which is left to
         --  fire: a timer that fires with nothing due does nothing.

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         Timer_Armed := True;
         Timer_Due := Start + Wait;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb-hid: the timer refused a repeat");
   end Arm_Repeat;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server (Sources : Rose.Capabilities.Capability) is
   begin
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Create_Signal_Cap);

      Has_Console := Open_Console;
      Tracing := Has_Argument ("self-tests");

      Work_Signal := Rose.System_Calls.Create_Signal_Cap (Work_Bit);
      Offers_Signal := Rose.System_Calls.Create_Signal_Cap (Offers_Bit);
      Report_Signal := Rose.System_Calls.Create_Signal_Cap (Report_Bit);
      Repeat_Signal := Rose.System_Calls.Create_Signal_Cap (Repeat_Bit);
      Rose.Server.Set_Signal_Handler (Context, Work_Bit, On_Work'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Offers_Bit, On_Offers'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Report_Bit, On_Reports'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Repeat_Bit, On_Repeat'Access);

      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);

      Rose.Interfaces.Devices.Input_Sources.Client.Open
        (Server.Sources, Sources);
      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
      Rose.Interfaces.Devices.Usb_Registry.Client.Open
        (Registry, USB_Registry_Cap);

      if Sources = Rose.Capabilities.Null_Capability then
         Put_Line ("usb-hid: no Input_Sources: keys and movement are lost");
      end if;

      --  The handlers are registered when the work signal comes, once
      --  the launch call has completed, so that usb's lines on the
      --  console come after the install's.

      Raise_Signal (Work_Signal);
   end Create_Server;

   ----------
   -- Drop --
   ----------

   procedure Drop
     (Index          : Device_Index;
      Release_Device : Boolean)
   is
      Device : Device_State renames Devices (Index);
   begin
      if Device.Has_Source then
         begin
            Listeners (Index).Release;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Listener_Client.Close (Listeners (Index));
      end if;

      if Release_Device then
         begin
            Clients (Index).Release;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end if;

      Device_Client.Close (Clients (Index));
      Device := (others => <>);
   end Drop;

   -------------------
   -- Find_Endpoint --
   -------------------

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural)
      return Natural
   is
      Interface_Type : constant := 4;
      Endpoint_Type  : constant := 5;
      Interrupt      : constant := 3;
      P              : Stream_Element_Offset := Configuration'First;
      In_Ours        : Boolean := False;
   begin
      while P + 3 <= Configuration'Last loop
         declare
            Length  : constant Stream_Element := Configuration (P);
            Kind_Of : constant Stream_Element := Configuration (P + 1);
         begin
            exit when Length < 4;

            if Kind_Of = Interface_Type then
               In_Ours := Natural (Configuration (P + 2)) = Number
                 and then Configuration (P + 3) = 0;
            elsif Kind_Of = Endpoint_Type and then In_Ours
              and then Configuration (P + 3) mod 4 = Interrupt
              and then Configuration (P + 2) >= 128
            then
               return Natural (Configuration (P + 2));
            end if;

            P := P + Stream_Element_Offset (Length);
         end;
      end loop;

      return 0;
   end Find_Endpoint;

   ------------------
   -- Has_Argument --
   ------------------

   function Has_Argument (Name : String) return Boolean is
      use System.Storage_Elements;

      Header_Size : constant := 8;
      --  A tag starts with its type and its size, each four bytes. The
      --  command line's text follows, ending with a zero byte.

      Tag    : Storage_Array (1 .. 512) := (others => 0);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Storage_Count;
      Start  : Storage_Offset;
   begin
      Rose.System_Calls.Initialize_Send (Params, Command_Line_Cap);
      Rose.System_Calls.Send_Buffer
        (Params, Tag'Length, Tag'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) <= Header_Size
      then
         return False;
      end if;

      Size :=
        Storage_Count'Min (Tag'Length, Storage_Count (Params.Data (0)));

      Start := Tag'First + Header_Size;
      while Start <= Size loop
         declare
            Finish : Storage_Offset := Start;
         begin
            while Finish <= Size
              and then Tag (Finish) /= 0
              and then Tag (Finish) /= Character'Pos (' ')
            loop
               Finish := Finish + 1;
            end loop;

            if Natural (Finish - Start) = Name'Length then
               declare
                  Same : Boolean := True;
               begin
                  for I in Name'Range loop
                     if Tag (Start + Storage_Offset (I - Name'First))
                       /= Character'Pos (Name (I))
                     then
                        Same := False;
                     end if;
                  end loop;
                  if Same then
                     return True;
                  end if;
               end;
            end if;

            exit when Finish > Size or else Tag (Finish) = 0;
            Start := Finish + 1;
         end;
      end loop;

      return False;
   end Has_Argument;

   ---------
   -- Hex --
   ---------

   function Hex (Value : Natural; Width : Positive) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. Width);
      V         : Natural := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digits_Of (V mod 16 + 1);
         V := V / 16;
      end loop;
      return Result;
   end Hex;

   -----------
   -- Image --
   -----------

   function Image (N : Interfaces.Integer_32) return String is
      S : constant String := Interfaces.Integer_32'Image (N);
   begin
      return (if N < 0 then S else S (S'First + 1 .. S'Last));
   end Image;

   ---------------------
   -- Keyboard_Report --
   ---------------------

   procedure Keyboard_Report
     (Index  : Device_Index;
      Report : Stream_Element_Array)
   is
      Device  : Device_State renames Devices (Index);
      Current : Boot_Report := (others => 0);
      Pressed : Boolean := False;

      function Has_Key
        (Keys : Boot_Report;
         Key  : Stream_Element)
         return Boolean
      is (for some I in 3 .. Keys'Last => Keys (I) = Key);
      --  Whether Key is one of the six keys of Keys

   begin
      if Report'Length < 3 then
         return;
      end if;

      for I in 0 .. Stream_Element_Offset'Min (Report'Length, 8) - 1 loop
         Current (Current'First + I) := Report (Report'First + I);
      end loop;

      --  A keyboard with more keys down than it can report sends 01,
      --  ErrorRollOver, in every key's place, and 02 and 03 are its other
      --  errors (HID usage tables, section 10): keep the last report
      --  until it can tell again.

      for I in 3 .. Current'Last loop
         if Current (I) in 1 .. 3 then
            return;
         end if;
      end loop;

      for I in 3 .. Device.Previous'Last loop
         declare
            Key : constant Stream_Element := Device.Previous (I);
         begin
            if Key /= 0 and then not Has_Key (Current, Key) then
               if Device.Repeat_Key = Rose.Words.Word_8 (Key) then
                  Device.Repeat_Key := 0;
               end if;
               Send_Key (Index, Rose.Words.Word_8 (Key), False);
            end if;
         end;
      end loop;

      --  The modifiers before the keys pressed with them, so that Shift
      --  and a letter in one report give the capital (usages E0 to E7,
      --  in the order of the bits).

      for Bit in 0 .. 7 loop
         declare
            Mask : constant Stream_Element := 2 ** Bit;
            Down : constant Boolean := (Current (1) and Mask) /= 0;
         begin
            if Down /= ((Device.Previous (1) and Mask) /= 0) then
               Send_Key (Index, Rose.Words.Word_8 (16#E0# + Bit), Down);
            end if;
         end;
      end loop;

      for I in 3 .. Current'Last loop
         declare
            Key : constant Stream_Element := Current (I);
         begin
            if Key /= 0 and then not Has_Key (Device.Previous, Key) then
               Send_Key (Index, Rose.Words.Word_8 (Key), True);
               Device.Repeat_Key := Rose.Words.Word_8 (Key);
               Device.Repeat_At := Now + Repeat_Delay;
               Pressed := True;
            end if;
         end;
      end loop;

      Device.Previous := Current;

      if Pressed then
         if Tracing and then Device.Traced = 0 then
            Device.Traced := 1;
            Put_Line ("usb-hid: " & Name (Index) & ": a key: ok");
         end if;
         Arm_Repeat;
      end if;
   end Keyboard_Report;

   ------------------
   -- Mouse_Report --
   ------------------

   procedure Mouse_Report
     (Index  : Device_Index;
      Report : Stream_Element_Array)
   is
      Device  : Device_State renames Devices (Index);
      First   : constant Stream_Element_Offset := Report'First;
      Buttons : Rose.Words.Word;
      DX, DY  : Interfaces.Integer_32;
      DZ      : Interfaces.Integer_32 := 0;
   begin
      if Report'Length < 3 then
         return;
      end if;

      --  The boot mouse's buttons are bits 0 to 2, the left, right and
      --  middle, as On_Pointer's are. X and Y are positive right and
      --  down, as On_Pointer's are. A wheel, in a fourth byte, is
      --  positive away from the user, and On_Pointer's DZ towards.

      Buttons := Rose.Words.Word (Report (First) and 7);
      DX := Signed (Report (First + 1));
      DY := Signed (Report (First + 2));
      if Report'Length >= 4 then
         DZ := -Signed (Report (First + 3));
      end if;

      if Tracing and then Device.Traced < Max_Traced then
         Device.Traced := Device.Traced + 1;
         Put_Line ("usb-hid: " & Name (Index) & ": report "
                   & Image (DX) & " " & Image (DY) & " " & Image (DZ)
                   & " " & Image (Interfaces.Integer_32 (Buttons)));
      end if;

      Listeners (Index).On_Pointer (DX, DY, DZ, Buttons);
   end Mouse_Report;

   ----------
   -- Name --
   ----------

   function Name (Index : Device_Index) return String is
      Device : Device_State renames Devices (Index);
   begin
      return (case Device.Kind is
                 when Keyboard => "keyboard ",
                 when Mouse    => "mouse ")
        & Hex (Device.Vendor, 4) & ":" & Hex (Device.Product, 4);
   end Name;

   ---------
   -- Now --
   ---------

   function Now return Milliseconds is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         return 0;
      end if;
      return (Milliseconds (Params.Data (0))
              + Milliseconds (Params.Data (1)) * 2 ** 32)
        * Milliseconds_Per_Tick;
   end Now;

   ---------------
   -- On_Offers --
   ---------------

   procedure On_Offers is
      use Rose.Interfaces.Devices.Usb_Offers;
      Kind     : Natural;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural;
   begin
      for H in 1 .. Handler_Total loop
         begin
            loop
               Handlers (H).Next_Event
                 (Kind, Key, Class, Subclass, Protocol, Vendor, Product);
               exit when Kind = No_Event;
               if Kind = Offered then
                  begin
                     Accept_Offer
                       (H, Key, Class, Subclass, Protocol, Vendor, Product);
                  exception
                     when Rose.Interfaces.Objects.Invocation_Error =>

                        --  It went while it was on offer: its removal
                        --  comes next, and finds nothing to forget.

                        null;
                  end;
               elsif Kind = Gone then
                  for I in Devices'Range loop
                     if Devices (I).Used and then Devices (I).Handler = H
                       and then Devices (I).Key = Key
                     then
                        if Tracing or else not Devices (I).Restored then
                           Put_Line ("usb-hid: " & Name (I)
                                     & ": gone: its input source released");
                        end if;
                        Drop (I, Release_Device => False);
                     end if;
                  end loop;
               end if;
            end loop;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Put_Line ("usb-hid: a call to usb failed");
         end;
      end loop;
   end On_Offers;

   ---------------
   -- On_Repeat --
   ---------------

   procedure On_Repeat is
      Start : constant Milliseconds := Now + Milliseconds_Per_Tick;
      --  A tick early is on time: timer and get-ticks count the same
      --  ticks, but read them at different moments.
   begin
      if Timer_Armed and then Start >= Timer_Due then
         Timer_Armed := False;
      end if;

      for I in Devices'Range loop
         declare
            Device : Device_State renames Devices (I);
         begin
            if Device.Used and then Device.Repeat_Key /= 0
              and then Device.Repeat_At <= Start
            then
               Send_Key (I, Device.Repeat_Key, True);
               Device.Repeat_At := Device.Repeat_At + Repeat_Interval;

               --  Repeats that came late are not made up for.

               if Device.Repeat_At <= Start then
                  Device.Repeat_At := Start + Repeat_Interval;
               end if;
            end if;
         end;
      end loop;

      Arm_Repeat;
   end On_Repeat;

   ----------------
   -- On_Reports --
   ----------------

   procedure On_Reports is
      Reports : Stream_Element_Array (1 .. 1024);
      Last    : Stream_Element_Offset;
   begin
      for I in Devices'Range loop
         if Devices (I).Used and then Devices (I).Endpoint /= 0 then
            begin
               loop
                  Clients (I).Take_Reports
                    (Devices (I).Endpoint, Reports, Last);
                  exit when Last < Reports'First;

                  declare
                     P : Stream_Element_Offset := Reports'First;
                  begin
                     while P <= Last loop
                        declare
                           Length : constant Stream_Element_Offset :=
                                      Stream_Element_Offset (Reports (P));
                           Report : Stream_Element_Array renames
                                      Reports
                                        (P + 1
                                         .. Stream_Element_Offset'Min
                                           (Last, P + Length));
                        begin
                           case Devices (I).Kind is
                              when Keyboard =>
                                 Keyboard_Report (I, Report);
                              when Mouse =>
                                 Mouse_Report (I, Report);
                           end case;
                           P := P + 1 + Length;
                        end;
                     end loop;
                  end;
               end loop;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>

                  --  The device has gone, or input won't take its
                  --  reports: its source goes, and usb tells of its
                  --  removal next, if it has gone.

                  Put_Line ("usb-hid: " & Name (I)
                            & ": a call failed: its input source released");
                  Drop (I, Release_Device => False);
            end;
         end if;
      end loop;
   end On_Reports;

   -------------
   -- On_Work --
   -------------

   procedure On_Work is
   begin
      if not Registered then
         Registered := True;
         Register (1);
         Register (2);
      end if;

      for I in Devices'Range loop
         if Devices (I).Used and then Devices (I).Fresh then
            Devices (I).Fresh := False;
            Set_Up (I);
         end if;
      end loop;
   end On_Work;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Console_Writer_Cap,
                   Rose.Interfaces.Streams.Writer.Write_Endpoint);
      --  The console's Writer interface gives its Write cap
      --  by binding (#2206).
   begin
      if Write /= Rose.Capabilities.Null_Capability then
         Rose.Standard_Streams.Set (Standard_Output => Write);
         return True;
      else
         return False;
      end if;
   end Open_Console;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      if Has_Console then
         Ada.Text_IO.Put_Line (Text);
         Ada.Text_IO.Flush;
      end if;
   end Put_Line;

   ------------------
   -- Raise_Signal --
   ------------------

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Signal);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Raise_Signal;

   --------------
   -- Register --
   --------------

   procedure Register (Protocol : Natural) is
   begin
      if Handler_Total = Max_Handlers then
         return;
      end if;

      declare
         Offers : Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
           := Registry.Add_Class_Handler (Offers_Signal, 3, 1, Protocol);
      begin
         Handler_Total := Handler_Total + 1;
         Offers_Client.Open
           (Handlers (Handler_Total), Offers.Usb_Offers_Cap);
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb-hid: usb refused the handler");
   end Register;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin

      --  No key is held after a restore (ADR 0070, section 5): each
      --  device is gone, and its source with it, once usb says so, and
      --  the repeats stop now. The timer is a boot module, which lost
      --  its timers at the boot (#1378).

      for Device of Devices loop
         Device.Repeat_Key := 0;
      end loop;
      Timer_Armed := False;

      --  The console hears only of devices that weren't there at the
      --  checkpoint (#2056); usb-uhci says which have gone. With
      --  self-tests, the devices taken again are said, for test-boot.

      Returning := (others => <>);
      for I in Devices'Range loop
         if Devices (I).Used then
            Devices (I).Restored := True;
            Returning (I) := (Used    => True,
                              Kind    => Devices (I).Kind,
                              Vendor  => Devices (I).Vendor,
                              Product => Devices (I).Product);
         end if;
      end loop;

      --  usb's signal may have been raised before the checkpoint and not
      --  received.

      Raise_Signal (Offers_Signal);
   end Restored;

   --------------
   -- Send_Key --
   --------------

   procedure Send_Key
     (Index    : Device_Index;
      Position : Rose.Keyboard_Layouts.Key_Position;
      Pressed  : Boolean)
   is
      Result : Rose.Keyboard_Layouts.Key_Press_Array (1 .. 4);
      Last   : Natural;
   begin

      --  A usage that the layout doesn't know gives nothing.

      Rose.Keyboard_Layouts.Handle_Key
        (State    => Devices (Index).Layout,
         Position => Position,
         Pressed  => Pressed,
         Result   => Result,
         Last     => Last);

      if Devices (Index).Has_Source then
         for Press of Result (1 .. Last) loop
            Listeners (Index).On_Event
              (Rose.Keys.Pack (Press.Key, Press.Modifiers));
         end loop;
      end if;
   end Send_Key;

   ------------
   -- Set_Up --
   ------------

   procedure Set_Up (Index : Device_Index) is
      Device        : Device_State renames Devices (Index);
      Client        : Device_Client.Usb_Device_Client renames
                        Clients (Index);
      Configuration : Stream_Element_Array (1 .. 256);
      Last          : Stream_Element_Offset;
      Number        : Natural;
      Endpoint      : Natural;
   begin
      Number := Client.Interface_Number;

      --  SET_PROTOCOL to the boot protocol, whose reports have the
      --  layout that usb-hid reads (HID 1.11, section 7.2.6), and
      --  SET_IDLE with a duration of 0, so that the device reports only
      --  when something changes (section 7.2.4). A mouse may stall
      --  SET_IDLE, which the specification lets it.

      Client.Control_Out (16#21#, 16#0B#, 0, Number, No_Data);
      begin
         Client.Control_Out (16#21#, 16#0A#, 0, Number, No_Data);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      Client.Configuration (Configuration, Last);
      Endpoint := Find_Endpoint (Configuration (1 .. Last), Number);
      if Endpoint = 0 then
         Put_Line ("usb-hid: " & Name (Index)
                   & ": no interrupt IN endpoint: released");
         Drop (Index, Release_Device => True);
         return;
      end if;

      declare
         Listener : Rose.Interfaces.Devices.Input_Listener
           .Input_Listener_Object'Class := Sources.Add_Source;
      begin
         Listener_Client.Open
           (Listeners (Index), Listener.Input_Listener_Cap);
         Device.Has_Source := True;
      end;

      Client.Start_Interrupt_In (Endpoint, Report_Signal);
      Device.Endpoint := Endpoint;
      if not Device.Again then
         Put_Line ("usb-hid: " & Name (Index) & ": an input source, polling "
                   & "endpoint " & Hex (Endpoint, 2) & ": ok");
      elsif Tracing then
         Put_Line ("usb-hid: " & Name (Index)
                   & ": taken again after the restore, polling endpoint "
                   & Hex (Endpoint, 2) & ": ok");
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb-hid: " & Name (Index)
                   & ": could not set it up: released");
         Drop (Index, Release_Device => True);
   end Set_Up;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end USB_HID.Server;
