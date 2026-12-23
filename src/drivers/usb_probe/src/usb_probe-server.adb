with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Usb_Device.Client;
with Rose.Interfaces.Devices.Usb_Offers.Client;
with Rose.Interfaces.Devices.Usb_Registry.Client;
with Rose.Interfaces.Objects;

package body USB_Probe.Server is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;

   package Device_Client renames Rose.Interfaces.Devices.Usb_Device.Client;
   package Offers_Client renames Rose.Interfaces.Devices.Usb_Offers.Client;

   --  usb_probe registers three handlers, one for each kind, and a
   --  fourth while it has an offer to take, which usb answers at once:
   --  usb never calls a class process (#2012). It takes its offers when
   --  their signal comes.

   type Kind_Type is (Keyboard, Mouse, Stick);

   function Name (Kind : Kind_Type) return String
   is (case Kind is
          when Keyboard => "keyboard",
          when Mouse    => "mouse",
          when Stick    => "stick");

   type Taken_Interface is
      record
         Used     : Boolean := False;
         Fresh    : Boolean := False;
         --  Taken, and not yet probed
         Handler  : Natural := 0;
         Key      : Rose.Words.Word_32 := 0;
         --  The handler that took it, and the key it was offered with
         Kind     : Kind_Type := Keyboard;
         Vendor   : Natural := 0;
         Product  : Natural := 0;
         Endpoint : Natural := 0;
         --  The keyboard's interrupt IN endpoint, once it is polled
         Reports  : Natural := 0;
         --  The keyboard's reports taken so far
      end record;

   Max_Taken : constant := 8;
   type Taken_Index is range 1 .. Max_Taken;

   type Taken_Array is array (Taken_Index) of Taken_Interface;
   type Client_Array is array (Taken_Index) of Device_Client.Usb_Device_Client;

   Taken   : Taken_Array;
   Clients : Client_Array;

   Max_Handlers : constant := 4;
   type Handler_Array is
     array (1 .. Max_Handlers) of Offers_Client.Usb_Offers_Client;

   Handlers      : Handler_Array;
   Handler_Total : Natural := 0;
   Extra_Handler : Boolean := False;
   --  The handlers registered, each with its offers, and whether the
   --  fourth has been

   Registry    : Rose.Interfaces.Devices.Usb_Registry.Client
     .Usb_Registry_Client;
   Context     : aliased Rose.Server.Server_Context;
   Has_Console : Boolean := False;

   Work_Bit   : constant := 8;
   Offers_Bit : constant := 9;
   Report_Bit : constant := 10;
   --  An interface has been taken; usb has offers or removals for a
   --  handler; the keyboard has sent reports

   Work_Signal   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Offers_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Report_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;

   Wanted_Reports : constant := 3;
   --  The keyboard's reports that the test waits for

   Idle_Duration : constant := 25;
   --  The keyboard's SET_IDLE, in 4 ms: a report every 100 ms, with no
   --  key pressed

   No_Data : constant Stream_Element_Array (1 .. 0) := (others => 0);

   procedure Accept_Offer
     (Handler  : Positive;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural);
   --  Take the interface Key that Handler was offered, if it is one of
   --  the three kinds and there is room, and raise the work signal, or
   --  decline it

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural;
      Kind          : Stream_Element;
      Is_In         : Boolean)
      return Natural;
   --  The address of the first endpoint of interface Number, first
   --  alternate setting, of type Kind (2 for bulk, 3 for interrupt) and
   --  in the direction Is_In says, in the bytes of a configuration, or 0
   --  if there is none

   procedure Forget_Interface
     (Handler : Positive;
      Key     : Rose.Words.Word_32);
   --  The interface Key that Handler took has gone: check that a call to
   --  it fails, and forget it

   function Hex (Value : Natural; Width : Positive) return String;
   --  Value in hexadecimal, in Width digits

   function Image (N : Natural) return String;
   --  N without a leading space

   procedure Inquire (Index : Taken_Index);
   --  Send the stick a SCSI INQUIRY with the bulk-only transport, and
   --  write its vendor and product

   procedure On_Offers;
   --  Take each handler's events from usb: offers and removals

   procedure On_Reports;
   --  Take the keyboard's reports, and count them

   procedure On_Work;
   --  Probe the interfaces taken since the last time

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Probe (Index : Taken_Index);
   --  Read the device descriptor through the interface's cap, and then
   --  the keyboard's reports or the stick's INQUIRY

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability);
   --  Invoke the signal cap Signal, which never waits

   procedure Register (Class, Subclass, Protocol : Natural);
   --  Register a handler with usb, with Offers_Signal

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
      Put_Line ("usb_probe: offered class " & Image (Class)
                & " subclass " & Image (Subclass)
                & " protocol " & Image (Protocol)
                & ", device " & Hex (Vendor, 4) & ":" & Hex (Product, 4));

      --  Registering while an offer is waiting to be taken: usb answers
      --  at once, since it never waits on a class process (#2012). The
      --  fourth handler matches what the first two take first, so it is
      --  offered nothing.

      if not Extra_Handler then
         Extra_Handler := True;
         Register (3, Rose.Interfaces.Devices.Usb_Registry.Any,
                   Rose.Interfaces.Devices.Usb_Registry.Any);
         Put_Line ("usb_probe: registered another handler with an offer "
                   & "pending: ok");
      end if;

      if Class = 3 and then Subclass = 1 and then Protocol = 1 then
         Kind := Keyboard;
      elsif Class = 3 and then Subclass = 1 and then Protocol = 2 then
         Kind := Mouse;
      elsif Class = 8 and then Subclass = 6 and then Protocol = 80 then
         Kind := Stick;
      else
         Handlers (Handler).Decline (Key);
         Put_Line ("usb_probe: declined it");
         return;
      end if;

      for I in Taken'Range loop
         if not Taken (I).Used then
            declare
               Device : Rose.Interfaces.Devices.Usb_Device
                 .Usb_Device_Object'Class :=
                   Handlers (Handler).Get_Device (Key);
            begin
               Device_Client.Open (Clients (I), Device.Usb_Device_Cap);
            end;
            Handlers (Handler).Take (Key);
            Taken (I) := (Used    => True,
                          Fresh   => True,
                          Handler => Handler,
                          Key     => Key,
                          Kind    => Kind,
                          Vendor  => Vendor,
                          Product => Product,
                          others  => <>);
            Raise_Signal (Work_Signal);
            return;
         end if;
      end loop;

      Handlers (Handler).Decline (Key);
      Put_Line ("usb_probe: no room: declined it");
   end Accept_Offer;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
      Has_Console := Open_Console;

      Work_Signal := Rose.System_Calls.Create_Signal_Cap (Work_Bit);
      Report_Signal := Rose.System_Calls.Create_Signal_Cap (Report_Bit);
      Offers_Signal := Rose.System_Calls.Create_Signal_Cap (Offers_Bit);
      Rose.Server.Set_Signal_Handler (Context, Work_Bit, On_Work'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Offers_Bit, On_Offers'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Report_Bit, On_Reports'Access);

      Rose.Interfaces.Devices.Usb_Registry.Client.Open
        (Registry, USB_Registry_Cap);
      Register (3, 1, 1);
      Register (3, 1, 2);
      Register (8, 6, 80);
   end Create_Server;

   -------------------
   -- Find_Endpoint --
   -------------------

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural;
      Kind          : Stream_Element;
      Is_In         : Boolean)
      return Natural
   is
      Interface_Type : constant := 4;
      Endpoint_Type  : constant := 5;
      P              : Stream_Element_Offset := Configuration'First;
      In_Ours        : Boolean := False;
   begin
      while P + 3 <= Configuration'Last loop
         declare
            Length : constant Stream_Element := Configuration (P);
            Kind_Of : constant Stream_Element := Configuration (P + 1);
         begin
            exit when Length < 4;

            if Kind_Of = Interface_Type then
               In_Ours := Natural (Configuration (P + 2)) = Number
                 and then Configuration (P + 3) = 0;
            elsif Kind_Of = Endpoint_Type and then In_Ours
              and then Configuration (P + 3) mod 4 = Kind
              and then (Configuration (P + 2) >= 128) = Is_In
            then
               return Natural (Configuration (P + 2));
            end if;

            P := P + Stream_Element_Offset (Length);
         end;
      end loop;

      return 0;
   end Find_Endpoint;

   ----------------------
   -- Forget_Interface --
   ----------------------

   procedure Forget_Interface
     (Handler : Positive;
      Key     : Rose.Words.Word_32)
   is
      use type Rose.Words.Word_32;
   begin
      for I in Taken'Range loop
         if Taken (I).Used and then Taken (I).Handler = Handler
           and then Taken (I).Key = Key
         then
            Put_Line ("usb_probe: " & Name (Taken (I).Kind) & ": gone");
            begin
               declare
                  Number : constant Natural := Clients (I).Interface_Number;
                  pragma Unreferenced (Number);
               begin
                  Put_Line ("usb_probe: " & Name (Taken (I).Kind)
                            & ": a call through its old cap still works");
               end;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Put_Line ("usb_probe: " & Name (Taken (I).Kind)
                            & ": a call through its old cap fails: ok");
            end;
            Device_Client.Close (Clients (I));
            Taken (I) := (others => <>);
         end if;
      end loop;
   end Forget_Interface;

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

   function Image (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   -------------
   -- Inquire --
   -------------

   procedure Inquire (Index : Taken_Index) is
      Client        : Device_Client.Usb_Device_Client renames
                        Clients (Index);
      Configuration : Stream_Element_Array (1 .. 256);
      Last          : Stream_Element_Offset;
      Bulk_In       : Natural;
      Bulk_Out      : Natural;
      Command       : Stream_Element_Array (1 .. 31) := (others => 0);
      Data          : Stream_Element_Array (1 .. 36) := (others => 0);
      Status        : Stream_Element_Array (1 .. 13) := (others => 0);
      Data_Last     : Stream_Element_Offset;
      Status_Last   : Stream_Element_Offset;

      function Text (First, Last : Stream_Element_Offset) return String;
      --  Data (First .. Last) as characters, without trailing spaces

      ----------
      -- Text --
      ----------

      function Text (First, Last : Stream_Element_Offset) return String is
         Result : String (1 .. Natural (Last - First + 1));
         Length : Natural := 0;
      begin
         for I in First .. Last loop
            Result (Natural (I - First + 1)) :=
              Character'Val (Data (I));
            if Data (I) /= 32 then
               Length := Natural (I - First + 1);
            end if;
         end loop;
         return Result (1 .. Length);
      end Text;

   begin
      Client.Configuration (Configuration, Last);
      Bulk_In :=
        Find_Endpoint (Configuration (1 .. Last), Client.Interface_Number,
                       2, True);
      Bulk_Out :=
        Find_Endpoint (Configuration (1 .. Last), Client.Interface_Number,
                       2, False);
      if Bulk_In = 0 or else Bulk_Out = 0 then
         Put_Line ("usb_probe: stick: no bulk endpoints");
         return;
      end if;

      --  The command block wrapper: "USBC", a tag, 36 bytes to come in,
      --  LUN 0, and the six bytes of INQUIRY for 36 bytes.

      Command (1 .. 4) := (16#55#, 16#53#, 16#42#, 16#43#);
      Command (5) := 1;
      Command (9) := 36;
      Command (13) := 16#80#;
      Command (15) := 6;
      Command (16 .. 21) := (16#12#, 0, 0, 0, 36, 0);

      Client.Bulk_Write (Bulk_Out, Command);
      Client.Bulk_Read (Bulk_In, Data, Data_Last);
      Client.Bulk_Read (Bulk_In, Status, Status_Last);

      if Data_Last < 32
        or else Status_Last /= 13
        or else Status (1 .. 4) /= (16#55#, 16#53#, 16#42#, 16#53#)
        or else Status (13) /= 0
      then
         Put_Line ("usb_probe: stick: INQUIRY failed");
      else
         Put_Line ("usb_probe: stick: INQUIRY: vendor " & Text (9, 16)
                   & ", product " & Text (17, 32) & ": ok");
      end if;
   end Inquire;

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
                  Accept_Offer
                    (H, Key, Class, Subclass, Protocol, Vendor, Product);
               elsif Kind = Gone then
                  Forget_Interface (H, Key);
               end if;
            end loop;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Put_Line ("usb_probe: handler " & Image (H)
                         & ": a call to usb failed");
         end;
      end loop;
   end On_Offers;

   ----------------
   -- On_Reports --
   ----------------

   procedure On_Reports is
      Reports : Stream_Element_Array (1 .. 1024);
      Last    : Stream_Element_Offset;
   begin
      for I in Taken'Range loop
         if Taken (I).Used and then Taken (I).Endpoint /= 0
           and then Taken (I).Reports < Wanted_Reports
         then
            begin
               Clients (I).Take_Reports (Taken (I).Endpoint, Reports, Last);

               declare
                  P : Stream_Element_Offset := Reports'First;
               begin
                  while P <= Last loop
                     Taken (I).Reports := Taken (I).Reports + 1;
                     P := P + 1 + Stream_Element_Offset (Reports (P));
                  end loop;
               end;

               if Taken (I).Reports >= Wanted_Reports then
                  Put_Line ("usb_probe: keyboard: "
                            & Image (Taken (I).Reports)
                            & " reports: ok");

                  --  Reports only when a key changes, from now on

                  Clients (I).Control_Out
                    (16#21#, 16#0A#, 0, Clients (I).Interface_Number,
                     No_Data);
               end if;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;
      end loop;
   end On_Reports;

   -------------
   -- On_Work --
   -------------

   procedure On_Work is
   begin
      for I in Taken'Range loop
         if Taken (I).Used and then Taken (I).Fresh then
            Taken (I).Fresh := False;
            begin
               Probe (I);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Put_Line ("usb_probe: " & Name (Taken (I).Kind)
                            & ": a call failed");
            end;
         end if;
      end loop;
   end On_Work;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Console_Writer_Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Rose.Standard_Streams.Set (Standard_Output => Params.Caps (0));
         return True;
      else
         return False;
      end if;
   end Open_Console;

   -----------
   -- Probe --
   -----------

   procedure Probe (Index : Taken_Index) is
      Item       : Taken_Interface renames Taken (Index);
      Client     : Device_Client.Usb_Device_Client renames Clients (Index);
      Where      : constant String := "usb_probe: " & Name (Item.Kind);
      Descriptor : Stream_Element_Array (1 .. 18);
      Last       : Stream_Element_Offset;
   begin
      Client.Device_Descriptor (Descriptor, Last);
      if Last /= 18 then
         Put_Line (Where & ": short device descriptor");
         return;
      end if;

      declare
         Vendor  : constant Natural :=
                     Natural (Descriptor (9))
                     + 256 * Natural (Descriptor (10));
         Product : constant Natural :=
                     Natural (Descriptor (11))
                     + 256 * Natural (Descriptor (12));
      begin
         Put_Line (Where & ": device descriptor through its cap: device "
                   & Hex (Vendor, 4) & ":" & Hex (Product, 4)
                   & (if Vendor = Item.Vendor and then Product = Item.Product
                      then ": ok" else ": not the device offered"));
      end;

      case Item.Kind is
         when Keyboard =>
            declare
               Configuration : Stream_Element_Array (1 .. 256);
               Number        : constant Natural := Client.Interface_Number;
               Endpoint      : Natural;
            begin
               Client.Configuration (Configuration, Last);
               Endpoint :=
                 Find_Endpoint (Configuration (1 .. Last), Number, 3, True);
               if Endpoint = 0 then
                  Put_Line (Where & ": no interrupt IN endpoint");
                  return;
               end if;

               --  SET_IDLE, so that the keyboard reports with no key
               --  pressed (HID 1.11, section 7.2.4)

               Client.Control_Out
                 (16#21#, 16#0A#, Idle_Duration * 256, Number, No_Data);
               Client.Start_Interrupt_In (Endpoint, Report_Signal);
               Item.Endpoint := Endpoint;
               Put_Line (Where & ": polling endpoint " & Hex (Endpoint, 2));
            end;
         when Mouse =>
            null;
         when Stick =>
            Inquire (Index);
      end case;
   end Probe;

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

   procedure Register (Class, Subclass, Protocol : Natural) is
   begin
      if Handler_Total = Max_Handlers then
         return;
      end if;

      declare
         Offers : Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
           := Registry.Add_Class_Handler
                (Offers_Signal, Class, Subclass, Protocol);
      begin
         Handler_Total := Handler_Total + 1;
         Offers_Client.Open
           (Handlers (Handler_Total), Offers.Usb_Offers_Cap);
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb_probe: usb refused the handler");
   end Register;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end USB_Probe.Server;
