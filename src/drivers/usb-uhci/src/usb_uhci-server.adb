with Ada.Text_IO;
with System;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Devices.Interrupt_Handler.Server;
with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Devices.Usb_Controller.Server;
with Rose.Interfaces.Devices.Usb_Device.Client;
with Rose.Interfaces.Devices.Usb_Device.Server;
with Rose.Interfaces.Devices.Usb_Registry.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;
with Rose.Interfaces.Time.Timer.Client;

with Rose.USB.Descriptors;
with Rose.USB.Enumeration;
with Rose.USB.Requests;

with USB_UHCI.Host;

package body USB_UHCI.Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_8;
   use type Rose.Words.Word_16;
   use type System.Address;
   use type Rose.Words.Word_32;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.USB.Speed_Type;
   use type Rose.USB.Transfer_Status;
   use Rose.USB.Enumeration;

   package Usb_Controller_Server renames
     Rose.Interfaces.Devices.Usb_Controller.Server;
   package Usb_Device_Server renames
     Rose.Interfaces.Devices.Usb_Device.Server;

   Device_Error : exception;
   --  A USB_Device call that fails: the generated server answers it
   --  with an error, and the caller raises

   --  One object is Restorable, so that the controllers are taken and
   --  their devices found again after a restore. One for each interrupt
   --  line that a controller is on takes its interrupts.

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restorable_Object);

   type Interrupt_Object is
     new Rose.Interfaces.Devices.Interrupt_Handler.Server
       .Interrupt_Handler_Interface
     with record
        Index : Controller_Index := 0;
     end record;

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word);

   --  One object is the USB_Controller that usb takes the changes from
   --  (#2012). One for each interface of each device that is set up is
   --  its USB_Device, attached when the device is set up, which gives it
   --  an identifier, and so caps, of its own, and detached when it goes,
   --  which rescinds them (ADR 0070, sections 2 and 4).

   type Controller_Object is limited new
     Usb_Controller_Server.Usb_Controller_Interface with null record;

   overriding function Usb_Controller_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Next_Change
     (Item     : in out Controller_Object;
      Kind     : out Natural;
      Key      : out Rose.Words.Word_32;
      Class    : out Natural;
      Subclass : out Natural;
      Protocol : out Natural;
      Vendor   : out Natural;
      Product  : out Natural);

   overriding function Get_Device
     (Item : in out Controller_Object;
      Key  : Rose.Words.Word_32)
      return Rose.Interfaces.Devices.Usb_Device.Usb_Device_Object'Class;

   type Toggle_Array is array (Rose.Words.Word_8 range 0 .. 31) of Natural;
   --  The data toggle of each endpoint, by its number, plus 16 for IN

   type Device_Object is limited new
     Usb_Device_Server.Usb_Device_Interface with
      record
         Active  : Boolean := False;
         Index   : Controller_Index := 0;
         Port    : Positive := 1;
         Number  : Positive := 1;
         --  The interface's place in its device's configuration
         Key     : Rose.Words.Word_32 := 0;
         Toggles : Toggle_Array := (others => 0);
      end record;

   overriding function Usb_Device_Cap
     (Item : in out Device_Object)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Device_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Release (Item : in out Device_Object);
   --  The holder gives the interface up: forget it, and report it gone.
   --  The generated server then detaches it, which rescinds its caps.

   overriding procedure Device_Descriptor
     (Item       : in out Device_Object;
      Descriptor : out Ada.Streams.Stream_Element_Array;
      Last       : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Configuration
     (Item       : in out Device_Object;
      Descriptor : out Ada.Streams.Stream_Element_Array;
      Last       : out Ada.Streams.Stream_Element_Offset);

   overriding function Interface_Number
     (Item : in out Device_Object)
      return Natural;

   overriding procedure Control_In
     (Item         : in out Device_Object;
      Request_Type : Natural;
      Request      : Natural;
      Value        : Natural;
      Index        : Natural;
      Data         : out Ada.Streams.Stream_Element_Array;
      Last         : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Control_Out
     (Item         : in out Device_Object;
      Request_Type : Natural;
      Request      : Natural;
      Value        : Natural;
      Index        : Natural;
      Data         : Ada.Streams.Stream_Element_Array);

   overriding procedure Bulk_Read
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Data     : out Ada.Streams.Stream_Element_Array;
      Last     : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Bulk_Write
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Data     : Ada.Streams.Stream_Element_Array);

   overriding procedure Start_Interrupt_In
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Signal   : Rose.Capabilities.Capability);

   overriding procedure Take_Reports
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Reports  : out Ada.Streams.Stream_Element_Array;
      Last     : out Ada.Streams.Stream_Element_Offset);

   Port_Count : constant := 2;
   --  Every UHCI controller's root hub has two ports

   type Flag_Array is array (Controller_Index) of Boolean;
   type Cap_Array is array (Controller_Index) of Rose.Capabilities.Capability;
   type Identifier_Array is
     array (Controller_Index) of Rose.Objects.Capability_Identifier;
   type Controller_Array is
     array (Controller_Index) of USB_UHCI.Host.UHCI_Controller;
   type Interrupt_Array is array (Controller_Index) of aliased
     Interrupt_Object;
   type Device_Table is
     array (Controller_Index, 1 .. Port_Count) of Device_Record;
   type Pool_Array is array (Controller_Index) of Address_Pool;

   Context        : aliased Rose.Server.Server_Context;
   The_Restorable : aliased Restorable_Object;
   The_Controller : aliased Controller_Object;
   Interrupts     : Interrupt_Array;
   Controllers    : Controller_Array;

   Max_Objects : constant := 16;
   --  The interfaces set up at once, on every controller: two root
   --  ports each, and a device has one to four interfaces

   type Object_Index is range 1 .. Max_Objects;
   type Object_Array is array (Object_Index) of aliased Device_Object;

   Objects : Object_Array;

   --  The changes that usb takes with Next_Change, oldest first

   type Change_Record is
      record
         Kind : Natural := 0;
         Key  : Rose.Words.Word_32 := 0;
         Id   : Rose.USB.Descriptors.Interface_Descriptor;
         Device : Rose.USB.Descriptors.Device_Descriptor;
      end record;

   Max_Changes : constant := 64;
   type Change_Array is array (1 .. Max_Changes) of Change_Record;

   Changes      : Change_Array;
   First_Change : Positive := 1;
   Change_Count : Natural := 0;

   Next_Key : Rose.Words.Word_32 := 0;
   --  The key of the last interface reported. A restore keeps it, so
   --  that no key is used twice.

   Changed_Signal : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The signal cap that usb gave for Add_Controller, which says that
   --  there are changes to take

   --  The interrupt IN endpoints that are polled, in the slots of their
   --  controller's schedule, with the reports that have come and not
   --  been taken

   Max_Queued_Reports : constant := 16;

   type Queued_Report is
      record
         Length : Natural := 0;
         Data   : USB_UHCI.Host.Report_Buffer := (others => 0);
      end record;

   type Report_Queue is array (1 .. Max_Queued_Reports) of Queued_Report;

   type Interrupt_Endpoint is
      record
         Used     : Boolean := False;
         Object   : Object_Index := 1;
         Endpoint : Rose.Words.Word_8 := 0;
         Signal   : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
         Halted   : Boolean := False;
         Reports  : Report_Queue;
         First    : Positive := 1;
         Count    : Natural := 0;
      end record;

   type Interrupt_Endpoint_Array is
     array (Controller_Index, USB_UHCI.Host.Interrupt_Slot)
     of Interrupt_Endpoint;

   Interrupt_Endpoints : Interrupt_Endpoint_Array;

   Present : Flag_Array := (others => False);
   --  The controller's slots hold a controller: init gave its requests

   Registered : Flag_Array := (others => False);
   --  The controller's interrupt is registered, with its own interrupt
   --  object, which sees to that controller. Two controllers on the same
   --  line each have a handler there, and the kernel sends both of them
   --  the interrupt (#1965), even while the process is busy (#2016).

   Running : Flag_Array := (others => False);
   --  The controller is started, and its ports are polled

   Ack_Caps : Cap_Array := (others => Rose.Capabilities.Null_Capability);
   --  The kernel masks a controller's line, which is level-triggered and
   --  shared, when it sends the interrupt, and the line is unmasked once
   --  every process on it has acknowledged, with these (#1965)

   Heard_From : Flag_Array := (others => False);
   --  The controller has raised an interrupt of its own, which the
   --  console has been told of

   Devices : Device_Table;
   Pools   : Pool_Array := (others => Empty_Pool);
   --  What each port has, and the addresses of each controller's bus

   Before  : Device_Table;
   Pending : array (Controller_Index, 1 .. Port_Count) of Boolean :=
               (others => (others => False));
   --  What each port had at the checkpoint, and whether that device has
   --  yet to be found again since the restore. One that is found again
   --  is set up without a word on the console, which reports only what
   --  changed while the machine was off: the user saw the rest before
   --  (#2056).

   Settle_Polls : constant := 4;
   Settling     : Natural := 0;
   --  The polls after a restore before a device that hasn't been found
   --  again is reported gone. A port can take a moment to see its device
   --  again after the controller is reset.

   Has_Console : Boolean := False;

   Timer       : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Poll_Signal : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   Poll_Armed  : Boolean := False;
   --  A timer is set to signal the next poll

   Poll_Signal_Bit : constant := 9;
   --  The host's waits have bit 8

   Poll_Interval : constant := 250;
   --  UHCI has no interrupt for a device plugged in or unplugged, so the
   --  root ports are read four times a second

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  For the calls with buffers that the handover makes.

   Format : constant Rose.Words.Word_32 := 2;
   --  The version of this server's part of the state (#1094): 2 since
   --  it serves USB_Device and USB_Controller (#2012).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's.

   Restorable_Id : Rose.Objects.Capability_Identifier := 0;
   Interrupt_Ids : Identifier_Array := (others => 0);
   Controller_Id : Rose.Objects.Capability_Identifier := 0;

   Max_Old_Keys : constant := Max_Objects;
   type Key_Array is array (1 .. Max_Old_Keys) of Rose.Words.Word_32;
   Old_Keys      : Key_Array := (others => 0);
   Old_Key_Count : Natural := 0;
   --  The interfaces of the version that this one takes over from, which
   --  are reported gone, since their objects are that version's

   procedure Acknowledge (Index : Controller_Index);
   --  Acknowledge controller Index's interrupt

   function Acknowledge_Name (Index : Controller_Index) return String
   is ("acknowledge-" & Character'Val (Character'Pos ('0') + Natural (Index)));
   --  Ack_Caps (Index), in the handover's named caps

   Changed_Name : constant String := "usb-changed";
   --  Changed_Signal, in the handover's named caps

   procedure Arm_Poll;
   --  Set the timer for the next poll, unless it is set already or there
   --  is no controller to poll

   procedure Attach_Interfaces
     (Index : Controller_Index;
      Port  : Positive);
   --  Attach an object for each interface of the device just set up on
   --  Index's Port, and report each to usb

   procedure Check_Controller (Index : Controller_Index);
   --  Read controller Index's status, if it is running, and clear it,
   --  and see to the reports of every interrupt endpoint

   procedure Detach_Port
     (Index : Controller_Index;
      Port  : Positive);
   --  The device on Index's Port has gone: detach its interfaces'
   --  objects, which rescinds their caps, and report them gone

   function Device_Of (Item : Device_Object) return Device_Record;
   --  The device that Item is an interface of. Raise Device_Error if Item
   --  is no longer attached.

   procedure Do_Control
     (Item   : in out Device_Object;
      Setup  : Rose.USB.Requests.Setup_Packet;
      Data   : in out Rose.USB.Byte_Array;
      Length : out Natural);
   --  Make a control transfer on endpoint 0 of Item's device, and raise
   --  Device_Error if it doesn't complete

   function Endpoint_Of
     (Item     : Device_Object;
      Endpoint : Natural;
      Kind     : Rose.Words.Word_8;
      Is_In    : Boolean)
      return Rose.USB.Descriptors.Endpoint_Descriptor;
   --  The descriptor of Item's interface's endpoint whose address is
   --  Endpoint, which must be of Kind (2 for bulk, 3 for interrupt) and
   --  in the direction Is_In says. Raise Device_Error if it has none.

   function Find_Interrupt
     (Item     : Device_Object;
      Endpoint : Natural)
      return USB_UHCI.Host.Interrupt_Slot;
   --  The slot of Item's interrupt endpoint Endpoint, which
   --  Start_Interrupt_In started. Raise Device_Error if it hasn't.


   procedure Find_Controllers;
   --  See which controllers' slots hold one, and register for the
   --  interrupt of each

   function Has_Device (Index : Controller_Index) return Boolean;
   --  True if controller Index's PCI_Device slot gives a device: without
   --  one, init refuses its requests, and the slot is empty (#1983)

   function Image (N : Natural) return String;
   --  N without a leading space

   procedure Interrupted_At (Identifier : Rose.Objects.Capability_Identifier);
   --  An interrupt that came while the host waited, to the interrupt
   --  object Identifier: as Handle_Interrupt

   function Live (Index : Controller_Index) return Boolean;
   --  Whether controller Index is running, and was started since the
   --  machine was last reset, so that its DMA pages are mapped. Between
   --  a restore and Restored, Running still says what it did at the
   --  checkpoint, but the pages are gone, and an interrupt on a line
   --  that a controller shares, a poll, or a client's call can come
   --  first: none of them may touch the pages until then (#2229).

   procedure On_Poll;
   --  Read every running controller's root ports, set up the devices
   --  plugged in, and forget those unplugged

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console
   --  cap (USB_UHCI.Console_Writer_Cap)

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, if there is one, and
   --  flush it: Text_IO keeps what it writes until a flush, and the
   --  process never ends

   procedure Queue_Change (Item : Change_Record);
   --  Keep Item for usb to take. With Max_Changes kept already, the
   --  oldest is lost, and the console says so.

   procedure Raise_Changed;
   --  Raise usb's signal, if there are changes for it to take

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability);
   --  Invoke the signal cap Signal, which never waits

   procedure Register_With_USB;
   --  Give usb the USB_Controller, and keep the signal it returns

   procedure Remove_Object
     (Index         : Object_Index;
      Stop_Polling  : Boolean;
      Detach_Object : Boolean);
   --  Forget the interface of Objects (Index), and report it gone.
   --  Stop_Polling: take its interrupt endpoints out of the schedule,
   --  which a restore has reset already. Detach_Object: detach it, which
   --  rescinds its caps; Release has the generated server do that.

   procedure Service_Interrupts;
   --  Take the reports of every interrupt endpoint that is polled, queue
   --  them, and signal their holders

   procedure Signalled_While_Waiting (Bits : Rose.Words.Word);
   --  The signal bits that came while the host waited, as a transfer
   --  does: the poll's is raised again, so that On_Poll runs at the next
   --  receive (#2186)

   procedure Register_IRQ (Index : Controller_Index);
   --  Register Interrupts (Index) for controller Index's interrupt, and
   --  keep the cap that acknowledges it

   function Same_Device (Left, Right : Device_Record) return Boolean;
   --  Left and Right describe the same kind of device, set up the same
   --  way: its speed and its descriptors, but not its address

   procedure Start_Controllers;
   --  Map the DMA pages, and take and start every controller there is,
   --  each with no devices yet

   -----------------
   -- Acknowledge --
   -----------------

   procedure Acknowledge (Index : Controller_Index) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Ack_Caps (Index) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Ack_Caps (Index));
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Acknowledge;

   --------------
   -- Arm_Poll --
   --------------

   procedure Arm_Poll is
   begin
      if Poll_Armed or else Running = (Controller_Index => False) then
         return;
      end if;

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                    Timer.Set_Timer (Poll_Interval, Poll_Signal);
      begin

         --  The handle would only cancel the timer, which is left to
         --  expire.

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;

      Poll_Armed := True;
   end Arm_Poll;

   -----------------------
   -- Attach_Interfaces --
   -----------------------

   procedure Attach_Interfaces
     (Index : Controller_Index;
      Port  : Positive)
   is
      Device : Device_Record renames Devices (Index, Port);
   begin
      for Number in 1 .. Device.Configuration.Interface_Count loop
         if Device.Configuration.Interfaces (Number).Alternate = 0 then
            declare
               Found : Boolean := False;
            begin
               for K in Objects'Range loop
                  if not Objects (K).Active then
                     Next_Key := Next_Key + 1;
                     Objects (K).Active := True;
                     Objects (K).Index := Index;
                     Objects (K).Port := Port;
                     Objects (K).Number := Number;
                     Objects (K).Key := Next_Key;
                     Objects (K).Toggles := (others => 0);
                     Usb_Device_Server.Attach (Context, Objects (K)'Access);
                     Queue_Change
                       ((Kind   => Rose.Interfaces.Devices.Usb_Controller
                                     .Added,
                         Key    => Next_Key,
                         Id     => Device.Configuration.Interfaces (Number),
                         Device => Device.Device));
                     Found := True;
                     exit;
                  end if;
               end loop;

               if not Found then
                  Put_Line ("usb-uhci: controller " & Image (Natural (Index))
                            & " port " & Image (Port)
                            & ": no room for interface "
                            & Image (Number));
               end if;
            end;
         end if;
      end loop;
   end Attach_Interfaces;

   ---------------
   -- Bulk_Read --
   ---------------

   overriding procedure Bulk_Read
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Data     : out Ada.Streams.Stream_Element_Array;
      Last     : out Ada.Streams.Stream_Element_Offset)
   is
      Device     : constant Device_Record := Device_Of (Item);
      Descriptor : constant Rose.USB.Descriptors.Endpoint_Descriptor :=
                     Endpoint_Of (Item, Endpoint, 2, True);
      Buffer     : Rose.USB.Byte_Array (1 .. Data'Length);
      Length     : Natural;
      Status     : Rose.USB.Transfer_Status;
      Toggle     : Natural renames
                     Item.Toggles (16 + (Descriptor.Address and 16#0F#));
   begin
      if Data'Length > Rose.Interfaces.Devices.Usb_Device.Max_Transfer
        or else Device.Speed = Rose.USB.Low_Speed
      then
         raise Device_Error with "usb-uhci: bulk read refused";
      end if;

      Controllers (Item.Index).Bulk_Transfer
        (Device.Address, Descriptor.Address,
         Natural'Max (1, Natural (Descriptor.Max_Packet_Size)), Toggle,
         Buffer, Length, Status);

      if Status /= Rose.USB.Completed then
         raise Device_Error with "usb-uhci: bulk read failed";
      end if;

      for I in 1 .. Length loop
         Data (Data'First + Ada.Streams.Stream_Element_Offset (I - 1)) :=
           Ada.Streams.Stream_Element (Buffer (I));
      end loop;
      Last := Data'First + Ada.Streams.Stream_Element_Offset (Length) - 1;
   end Bulk_Read;

   ----------------
   -- Bulk_Write --
   ----------------

   overriding procedure Bulk_Write
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Data     : Ada.Streams.Stream_Element_Array)
   is
      Device     : constant Device_Record := Device_Of (Item);
      Descriptor : constant Rose.USB.Descriptors.Endpoint_Descriptor :=
                     Endpoint_Of (Item, Endpoint, 2, False);
      Buffer     : Rose.USB.Byte_Array (1 .. Data'Length);
      Length     : Natural;
      Status     : Rose.USB.Transfer_Status;
      Toggle     : Natural renames
                     Item.Toggles (Descriptor.Address and 16#0F#);
   begin
      if Data'Length > Rose.Interfaces.Devices.Usb_Device.Max_Transfer
        or else Device.Speed = Rose.USB.Low_Speed
      then
         raise Device_Error with "usb-uhci: bulk write refused";
      end if;

      for I in Buffer'Range loop
         Buffer (I) :=
           Rose.Words.Word_8
             (Data (Data'First + Ada.Streams.Stream_Element_Offset (I - 1)));
      end loop;

      Controllers (Item.Index).Bulk_Transfer
        (Device.Address, Descriptor.Address,
         Natural'Max (1, Natural (Descriptor.Max_Packet_Size)), Toggle,
         Buffer, Length, Status);

      if Status /= Rose.USB.Completed or else Length /= Data'Length then
         raise Device_Error with "usb-uhci: bulk write failed";
      end if;
   end Bulk_Write;

   ----------------------
   -- Check_Controller --
   ----------------------

   procedure Check_Controller (Index : Controller_Index) is
      Status : Rose.Words.Word_16;
   begin
      if Running (Index) then
         USB_UHCI.Host.Interrupted (Controllers (Index), Status);

         if Status /= 0 and then not Heard_From (Index) then
            Heard_From (Index) := True;
            Put_Line ("usb-uhci: controller " & Image (Natural (Index))
                      & ": its first interrupt");
         end if;
      end if;

      Service_Interrupts;
   end Check_Controller;

   -------------------
   -- Configuration --
   -------------------

   overriding procedure Configuration
     (Item       : in out Device_Object;
      Descriptor : out Ada.Streams.Stream_Element_Array;
      Last       : out Ada.Streams.Stream_Element_Offset)
   is
      Device : constant Device_Record := Device_Of (Item);
      Count  : constant Natural :=
                 Natural'Min
                   (Natural'Min
                      (Descriptor'Length,
                       Natural (Device.Configuration.Total_Length)),
                    Rose.Interfaces.Devices.Usb_Device.Max_Transfer);
      Buffer : Rose.USB.Byte_Array (1 .. Count);
      Length : Natural;
   begin
      Do_Control
        (Item,
         Rose.USB.Requests.Get_Descriptor
           (Rose.USB.Descriptors.Configuration_Type, 0,
            Rose.Words.Word_16 (Count)),
         Buffer, Length);
      for I in 1 .. Length loop
         Descriptor (Descriptor'First
                     + Ada.Streams.Stream_Element_Offset (I - 1)) :=
           Ada.Streams.Stream_Element (Buffer (I));
      end loop;
      Last := Descriptor'First + Ada.Streams.Stream_Element_Offset (Length)
        - 1;
   end Configuration;

   ----------------
   -- Control_In --
   ----------------

   overriding procedure Control_In
     (Item         : in out Device_Object;
      Request_Type : Natural;
      Request      : Natural;
      Value        : Natural;
      Index        : Natural;
      Data         : out Ada.Streams.Stream_Element_Array;
      Last         : out Ada.Streams.Stream_Element_Offset)
   is
      Buffer : Rose.USB.Byte_Array (1 .. Data'Length);
      Length : Natural;
   begin
      if Request_Type / 128 /= 1
        or else Request_Type > 255 or else Request > 255
        or else Value > 65535 or else Index > 65535
        or else Data'Length > Rose.Interfaces.Devices.Usb_Device.Max_Transfer
      then
         raise Device_Error with "usb-uhci: bad request";
      end if;

      Do_Control
        (Item,
         (Request_Type => Rose.Words.Word_8 (Request_Type),
          Request      => Rose.Words.Word_8 (Request),
          Value        => Rose.Words.Word_16 (Value),
          Index        => Rose.Words.Word_16 (Index),
          Length       => Rose.Words.Word_16 (Data'Length)),
         Buffer, Length);

      for I in 1 .. Length loop
         Data (Data'First + Ada.Streams.Stream_Element_Offset (I - 1)) :=
           Ada.Streams.Stream_Element (Buffer (I));
      end loop;
      Last := Data'First + Ada.Streams.Stream_Element_Offset (Length) - 1;
   end Control_In;

   -----------------
   -- Control_Out --
   -----------------

   overriding procedure Control_Out
     (Item         : in out Device_Object;
      Request_Type : Natural;
      Request      : Natural;
      Value        : Natural;
      Index        : Natural;
      Data         : Ada.Streams.Stream_Element_Array)
   is
      Standard_Request : constant Boolean := Request_Type / 32 = 0;
      Recipient        : constant Natural := Request_Type mod 32;
      Buffer           : Rose.USB.Byte_Array (1 .. Data'Length);
      Length           : Natural;

      Clear_Feature : constant := 1;
      Set_Interface : constant := 11;
   begin
      if Request_Type / 128 /= 0
        or else Request > 255 or else Value > 65535 or else Index > 65535
        or else Data'Length > Rose.Interfaces.Devices.Usb_Device.Max_Transfer
      then
         raise Device_Error with "usb-uhci: bad request";
      end if;

      --  The standard requests that would change the device for its
      --  other interfaces are the controller's.

      if Standard_Request
        and then Request in Rose.USB.Requests.Set_Address_Request
                          | Rose.USB.Requests.Set_Configuration_Request
                          | 7
      then
         raise Device_Error with "usb-uhci: request refused";
      end if;

      for I in Buffer'Range loop
         Buffer (I) :=
           Rose.Words.Word_8
             (Data (Data'First + Ada.Streams.Stream_Element_Offset (I - 1)));
      end loop;

      Do_Control
        (Item,
         (Request_Type => Rose.Words.Word_8 (Request_Type),
          Request      => Rose.Words.Word_8 (Request),
          Value        => Rose.Words.Word_16 (Value),
          Index        => Rose.Words.Word_16 (Index),
          Length       => Rose.Words.Word_16 (Data'Length)),
         Buffer, Length);

      --  The device starts the toggles again for an endpoint whose halt
      --  is cleared, and for every endpoint of an interface set.

      if Standard_Request and then Request = Clear_Feature
        and then Recipient = 2 and then Value = 0
      then
         Item.Toggles
           (Rose.Words.Word_8 (Index mod 16)
            + (if Index mod 256 >= 128 then 16 else 0)) := 0;
      elsif Standard_Request and then Request = Set_Interface then
         Item.Toggles := (others => 0);
      end if;
   end Control_Out;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command's only role is Cap_Set_Service: its own caps are
      --  install caps, in the slots that usb-uhci.driver and the install
      --  put them in, which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Rescind_Cap     => Rescind_Cap,
         Create_Signal   => Create_Signal_Cap);

      Has_Console := Open_Console;

      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
      Poll_Signal := Rose.System_Calls.Create_Signal_Cap (Poll_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Poll_Signal_Bit, On_Poll'Access);

      for I in Interrupts'Range loop
         Interrupts (I).Index := I;
      end loop;

      USB_UHCI.Host.Set_Interrupt_Hook (Interrupted_At'Access);
      USB_UHCI.Host.Set_Signal_Hook (Signalled_While_Waiting'Access);

      if Taken_Over then
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Restorable'Access, Restorable_Id);
         Usb_Controller_Server.Attach
           (Context, The_Controller'Access, Controller_Id);

         --  The old version's interfaces were its objects, which this
         --  version doesn't have: a call through one of their caps fails
         --  as if the device had gone, and usb is told that they have.

         for I in 1 .. Old_Key_Count loop
            Queue_Change
              ((Kind   => Rose.Interfaces.Devices.Usb_Controller.Removed,
                Key    => Old_Keys (I),
                others => <>));
         end loop;

         --  The interrupts come to Handle_Interrupt's endpoint, through
         --  the caps that the kernel copied from the old version, so
         --  this version needs the endpoint, but no caps of its own to
         --  it.

         for I in Registered'Range loop
            if Registered (I) then
               Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
                 (Context, Interrupts (I)'Access, Interrupt_Ids (I));
            end if;
         end loop;

         if Registered /= (Controller_Index => False) then
            Rose.Server.Create_Anonymous_Endpoint
              (Rose.Interfaces.Devices.Interrupt_Handler
                 .Handle_Interrupt_Endpoint);
         end if;
      else
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Restorable'Access);
         Usb_Controller_Server.Attach (Context, The_Controller'Access);
         Register_With_USB;
         Find_Controllers;
      end if;

      Start_Controllers;
      Arm_Poll;
      Raise_Changed;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -----------------
   -- Detach_Port --
   -----------------

   procedure Detach_Port
     (Index : Controller_Index;
      Port  : Positive)
   is
   begin
      for K in Objects'Range loop
         if Objects (K).Active
           and then Objects (K).Index = Index
           and then Objects (K).Port = Port
         then
            Remove_Object (K, Stop_Polling => True, Detach_Object => True);
         end if;
      end loop;
   end Detach_Port;

   -----------------------
   -- Device_Descriptor --
   -----------------------

   overriding procedure Device_Descriptor
     (Item       : in out Device_Object;
      Descriptor : out Ada.Streams.Stream_Element_Array;
      Last       : out Ada.Streams.Stream_Element_Offset)
   is
      Count  : constant Natural :=
                 Natural'Min (Descriptor'Length,
                              Rose.USB.Descriptors.Device_Length);
      Buffer : Rose.USB.Byte_Array (1 .. Count);
      Length : Natural;
   begin
      Do_Control
        (Item,
         Rose.USB.Requests.Get_Descriptor
           (Rose.USB.Descriptors.Device_Type, 0, Rose.Words.Word_16 (Count)),
         Buffer, Length);
      for I in 1 .. Length loop
         Descriptor (Descriptor'First
                     + Ada.Streams.Stream_Element_Offset (I - 1)) :=
           Ada.Streams.Stream_Element (Buffer (I));
      end loop;
      Last := Descriptor'First + Ada.Streams.Stream_Element_Offset (Length)
        - 1;
   end Device_Descriptor;

   ---------------
   -- Device_Of --
   ---------------

   function Device_Of (Item : Device_Object) return Device_Record is
   begin
      if not Item.Active
        or else not Devices (Item.Index, Item.Port).Present
        or else not Live (Item.Index)
      then
         raise Device_Error with "usb-uhci: the device has gone";
      end if;
      return Devices (Item.Index, Item.Port);
   end Device_Of;

   ----------------
   -- Do_Control --
   ----------------

   procedure Do_Control
     (Item   : in out Device_Object;
      Setup  : Rose.USB.Requests.Setup_Packet;
      Data   : in out Rose.USB.Byte_Array;
      Length : out Natural)
   is
      Device    : constant Device_Record := Device_Of (Item);
      Own_Number : constant Natural :=
                     Natural (Device.Configuration.Interfaces (Item.Number)
                              .Number);
      Recipient : constant Rose.Words.Word_8 := Setup.Request_Type mod 32;
      Target    : constant Natural := Natural (Setup.Index mod 256);
      Status    : Rose.USB.Transfer_Status;
   begin

      --  A request to an interface or an endpoint must be to this one,
      --  or to one of its endpoints, or to endpoint 0.

      if Recipient = 1 and then Target /= Own_Number then
         raise Device_Error with "usb-uhci: another interface's request";
      elsif Recipient = 2 and then Target mod 128 /= 0 then
         declare
            Found : Boolean := False;
            Own   : Rose.USB.Descriptors.Interface_Descriptor renames
                      Device.Configuration.Interfaces (Item.Number);
         begin
            for E in 1 .. Own.Endpoint_Count loop
               if Natural (Own.Endpoints (E).Address) = Target then
                  Found := True;
               end if;
            end loop;
            if not Found then
               raise Device_Error
                 with "usb-uhci: another interface's endpoint";
            end if;
         end;
      end if;

      Controllers (Item.Index).Control_Transfer
        (Device.Address, Device.Speed, Device.Max_Packet_Size, Setup,
         Data, Length, Status);
      if Status /= Rose.USB.Completed then
         raise Device_Error with "usb-uhci: control transfer failed";
      end if;
   end Do_Control;

   -----------------
   -- Endpoint_Of --
   -----------------

   function Endpoint_Of
     (Item     : Device_Object;
      Endpoint : Natural;
      Kind     : Rose.Words.Word_8;
      Is_In    : Boolean)
      return Rose.USB.Descriptors.Endpoint_Descriptor
   is
      Device : constant Device_Record := Device_Of (Item);
      Own    : Rose.USB.Descriptors.Interface_Descriptor renames
                 Device.Configuration.Interfaces (Item.Number);
   begin
      for E in 1 .. Own.Endpoint_Count loop
         declare
            Descriptor : Rose.USB.Descriptors.Endpoint_Descriptor renames
                           Own.Endpoints (E);
         begin
            if Natural (Descriptor.Address) = Endpoint
              and then Descriptor.Attributes mod 4 = Kind
              and then (Descriptor.Address >= 128) = Is_In
            then
               return Descriptor;
            end if;
         end;
      end loop;

      raise Device_Error with "usb-uhci: no such endpoint";
   end Endpoint_Of;

   ----------------------
   -- Find_Controllers --
   ----------------------

   procedure Find_Controllers is
      Count : Natural := 0;
   begin
      for I in Controller_Index loop
         Present (I) := Has_Device (I);

         if Present (I) then
            Count := Count + 1;

            declare
               use Rose.Words;
               PCI      : Rose.Interfaces.Devices.Pci_Device.Client
                 .Pci_Device_Client;
               Location : Word_32;
            begin
               Rose.Interfaces.Devices.Pci_Device.Client.Open
                 (PCI, PCI_Device_Cap (I));
               Location := PCI.Location;
               Put_Line
                 ("usb-uhci: controller " & Image (Natural (I))
                  & ": PCI bus " & Image (Natural (Location / 256))
                  & " slot " & Image (Natural (Location / 8 mod 32))
                  & " function " & Image (Natural (Location mod 8))
                  & ", interrupt line " & Image (PCI.Interrupt_Line));
            end;

            Registered (I) := True;
            Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
              (Context, Interrupts (I)'Access);
            Register_IRQ (I);
         end if;
      end loop;

      Put_Line ("usb-uhci: "
                & (if Count = 0 then "no" else Image (Count))
                & (if Count = 1 then " UHCI controller"
                   else " UHCI controllers"));
   end Find_Controllers;

   --------------------
   -- Find_Interrupt --
   --------------------

   function Find_Interrupt
     (Item     : Device_Object;
      Endpoint : Natural)
      return USB_UHCI.Host.Interrupt_Slot
   is
   begin
      for Slot in USB_UHCI.Host.Interrupt_Slot loop
         declare
            State : Interrupt_Endpoint renames
                      Interrupt_Endpoints (Item.Index, Slot);
         begin
            if State.Used
              and then Objects (State.Object)'Address = Item'Address
              and then Natural (State.Endpoint) = Endpoint
            then
               return Slot;
            end if;
         end;
      end loop;

      raise Device_Error with "usb-uhci: the endpoint isn't polled";
   end Find_Interrupt;

   ----------------
   -- Get_Device --
   ----------------

   overriding function Get_Device
     (Item : in out Controller_Object;
      Key  : Rose.Words.Word_32)
      return Rose.Interfaces.Devices.Usb_Device.Usb_Device_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      for K in Objects'Range loop
         if Objects (K).Active and then Objects (K).Key = Key then
            return Rose.Interfaces.Devices.Usb_Device.Client.From_Cap
              (Usb_Device_Server.Cap_Of (Context, Objects (K)));
         end if;
      end loop;

      raise Device_Error with "usb-uhci: no such interface";
   end Get_Device;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Code);
   begin

      --  The line may be shared, with another device or with the other
      --  controller, so the interrupt may be another's. The controller's
      --  status says whether it is its own; writing it back clears it,
      --  and the controller drops the line. Each controller on the line
      --  has its own handler, which is sent the interrupt too (#2016). It
      --  is acknowledged either way, or the line stays masked for every
      --  process on it (#1965).

      Check_Controller (Item.Index);
      Acknowledge (Item.Index);
   end Handle_Interrupt;

   ----------------
   -- Has_Device --
   ----------------

   function Has_Device (Index : Controller_Index) return Boolean is
      PCI : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;
   begin
      Rose.Interfaces.Devices.Pci_Device.Client.Open
        (PCI, PCI_Device_Cap (Index));
      return PCI.Vendor_Id /= 0;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Has_Device;

   -----------
   -- Image --
   -----------

   function Image (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   ----------------------
   -- Interface_Number --
   ----------------------

   overriding function Interface_Number
     (Item : in out Device_Object)
      return Natural
   is
      Device : constant Device_Record := Device_Of (Item);
   begin
      return Natural (Device.Configuration.Interfaces (Item.Number).Number);
   end Interface_Number;

   --------------------
   -- Interrupted_At --
   --------------------

   procedure Interrupted_At
     (Identifier : Rose.Objects.Capability_Identifier)
   is
      use type Rose.Objects.Capability_Identifier;
   begin
      for I in Controller_Index loop
         if Registered (I)
           and then Rose.Interfaces.Devices.Interrupt_Handler.Server
             .Identifier_Of (Context, Interrupts (I)'Access) = Identifier
         then
            Check_Controller (I);
            Acknowledge (I);
            return;
         end if;
      end loop;
   end Interrupted_At;

   ---------------------------
   -- Interrupt_Handler_Cap --
   ---------------------------

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Interrupt_Handler.Server.Cap_Of
         (Context, Item));

   ----------
   -- Live --
   ----------

   function Live (Index : Controller_Index) return Boolean
   is (Running (Index) and then Controllers (Index).Is_Started);

   -----------------
   -- Next_Change --
   -----------------

   overriding procedure Next_Change
     (Item     : in out Controller_Object;
      Kind     : out Natural;
      Key      : out Rose.Words.Word_32;
      Class    : out Natural;
      Subclass : out Natural;
      Protocol : out Natural;
      Vendor   : out Natural;
      Product  : out Natural)
   is
      pragma Unreferenced (Item);
   begin
      if Change_Count = 0 then
         Kind := Rose.Interfaces.Devices.Usb_Controller.No_Change;
         Key := 0;
         Class := 0;
         Subclass := 0;
         Protocol := 0;
         Vendor := 0;
         Product := 0;
         return;
      end if;

      declare
         Change : Change_Record renames Changes (First_Change);
         Added  : constant Boolean :=
                    Change.Kind = Rose.Interfaces.Devices.Usb_Controller.Added;
      begin
         Kind := Change.Kind;
         Key := Change.Key;
         Class := (if Added then Natural (Change.Id.Class) else 0);
         Subclass := (if Added then Natural (Change.Id.Subclass) else 0);
         Protocol := (if Added then Natural (Change.Id.Protocol) else 0);
         Vendor := (if Added then Natural (Change.Device.Vendor) else 0);
         Product := (if Added then Natural (Change.Device.Product) else 0);
      end;

      First_Change := First_Change mod Max_Changes + 1;
      Change_Count := Change_Count - 1;
   end Next_Change;

   -------------
   -- On_Poll --
   -------------

   procedure On_Poll is
      Event  : Port_Event;
      Result : Setup_Result;
   begin
      Poll_Armed := False;

      --  An interrupt that was lost leaves its reports in the schedule.

      Service_Interrupts;

      for I in Controller_Index loop
         if Live (I) then
            for Port in 1 .. Port_Count loop
               Poll_Port (Controllers (I), Port, Pools (I),
                          Devices (I, Port), Event, Result);

               declare
                  Where : constant String :=
                            "usb-uhci: controller " & Image (Natural (I))
                            & " port " & Image (Port) & ": ";
               begin
                  case Event is
                     when No_Change =>
                        null;
                     when Attached =>
                        if not Pending (I, Port)
                          or else not Same_Device
                            (Before (I, Port), Devices (I, Port))
                        then
                           Put_Line (Where & Summary (Devices (I, Port)));
                        end if;
                        Pending (I, Port) := False;
                        Attach_Interfaces (I, Port);
                     when Not_Attached =>
                        Pending (I, Port) := False;
                        Put_Line (Where & "device not set up: "
                                  & Result_Text (Result));
                     when Detached =>
                        Put_Line (Where & "device unplugged");
                        Detach_Port (I, Port);
                  end case;
               end;
            end loop;
         end if;
      end loop;

      if Settling > 0 then
         Settling := Settling - 1;
         if Settling = 0 then
            for I in Controller_Index loop
               for Port in 1 .. Port_Count loop
                  if Pending (I, Port) then
                     Pending (I, Port) := False;
                     Put_Line ("usb-uhci: controller " & Image (Natural (I))
                               & " port " & Image (Port)
                               & ": device gone since the checkpoint");
                  end if;
               end loop;
            end loop;
         end if;
      end if;

      Raise_Changed;
      Arm_Poll;
   end On_Poll;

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
   -- Queue_Change --
   ------------------

   procedure Queue_Change (Item : Change_Record) is
   begin
      if Change_Count = Max_Changes then
         Put_Line ("usb-uhci: a change for usb was lost");
         First_Change := First_Change mod Max_Changes + 1;
         Change_Count := Change_Count - 1;
      end if;

      Changes ((First_Change - 1 + Change_Count) mod Max_Changes + 1) := Item;
      Change_Count := Change_Count + 1;
   end Queue_Change;

   -------------------
   -- Raise_Changed --
   -------------------

   procedure Raise_Changed is
   begin
      if Change_Count > 0 then
         Raise_Signal (Changed_Signal);
      end if;
   end Raise_Changed;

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

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "usb-uhci: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      for I in Controller_Index loop
         Boolean'Read (Stream, Present (I));
         Boolean'Read (Stream, Registered (I));
         if Registered (I) then
            Rose.Objects.Capability_Identifier'Read
              (Stream, Interrupt_Ids (I));
            Ack_Caps (I) := Named.Cap (Acknowledge_Name (I));
         end if;
      end loop;

      Rose.Objects.Capability_Identifier'Read (Stream, Controller_Id);
      Rose.Words.Word_32'Read (Stream, Next_Key);
      Natural'Read (Stream, Old_Key_Count);
      if Old_Key_Count > Max_Old_Keys then
         raise Rose.Replacement.Bad_State with "usb-uhci: too many keys";
      end if;
      for I in 1 .. Old_Key_Count loop
         Rose.Words.Word_32'Read (Stream, Old_Keys (I));
      end loop;
      Changed_Signal := Named.Cap (Changed_Name);

      Taken_Over := True;
   end Read_State;

   ------------------
   -- Register_IRQ --
   ------------------

   --  The kernel sends the interrupt to the Handle_Interrupt endpoint
   --  itself, with the identifier of the cap it was given, which is
   --  Interrupts (Index)'s.

   procedure Register_IRQ (Index : Controller_Index) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Interrupt_Cap (Index));
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Server.Create_Endpoint
           (Rose.Interfaces.Devices.Interrupt_Handler
              .Handle_Interrupt_Endpoint,
            Rose.Interfaces.Devices.Interrupt_Handler.Server.Identifier_Of
              (Context, Interrupts (Index)'Access)));
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Ack_Caps (Index) := Params.Caps (0);
      else
         Put_Line
           ("usb-uhci: controller " & Image (Natural (Index))
            & ": no cap to acknowledge the interrupt");
      end if;
   end Register_IRQ;

   -----------------------
   -- Register_With_USB --
   -----------------------

   procedure Register_With_USB is
      Registry : Rose.Interfaces.Devices.Usb_Registry.Client
        .Usb_Registry_Client;
   begin

      --  usb answers at once: it takes the changes once this call has
      --  returned, when its own signal comes (#2012).

      Rose.Interfaces.Devices.Usb_Registry.Client.Open
        (Registry, USB_Registry_Cap);
      Changed_Signal := Registry.Add_Controller (The_Controller);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb-uhci: no usb to report the devices to");
   end Register_With_USB;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Device_Object) is
   begin
      for K in Objects'Range loop
         if Objects (K)'Address = Item'Address and then Item.Active then
            Remove_Object (K, Stop_Polling => True, Detach_Object => False);
            Raise_Changed;
         end if;
      end loop;
   end Release;

   -------------------
   -- Remove_Object --
   -------------------

   procedure Remove_Object
     (Index         : Object_Index;
      Stop_Polling  : Boolean;
      Detach_Object : Boolean)
   is
      Item : Device_Object renames Objects (Index);
   begin
      for Slot in USB_UHCI.Host.Interrupt_Slot loop
         declare
            State : Interrupt_Endpoint renames
                      Interrupt_Endpoints (Item.Index, Slot);
         begin
            if State.Used and then State.Object = Index then
               if Stop_Polling and then Live (Item.Index) then
                  Controllers (Item.Index).Stop_Interrupt (Slot);
               end if;
               Rose.System_Calls.Delete_Cap (State.Signal);
               State := (others => <>);
            end if;
         end;
      end loop;

      Item.Active := False;
      if Detach_Object then
         Usb_Device_Server.Detach (Context, Item'Access);
      end if;

      Queue_Change
        ((Kind   => Rose.Interfaces.Devices.Usb_Controller.Removed,
          Key    => Item.Key,
          others => <>));
   end Remove_Object;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Device_Object)
      return Rose.Capabilities.Capability
   is (Usb_Device_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Devices.Usb_Device.Resource_Interface));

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

      --  The checkpoint has the process, but not the controllers, which
      --  have been reset with their devices, nor the DMA pages, which are
      --  never saved (ADR 0007, section 6), nor the timer that was set
      --  for the next poll (#1378). The kernel registers the interrupts
      --  again itself. Every device is found from scratch, as if plugged
      --  in again (ADR 0070, section 5): the interfaces that there were
      --  are detached, which rescinds their caps, and reported gone, and
      --  those found are new ones. The schedule is gone with the pages,
      --  so the interrupt endpoints are only forgotten.
      --
      --  The console hears only of what changed while the machine was
      --  off (#2056): the devices there were are kept in Before, and one
      --  found again in its port is set up without a word, and one not
      --  found within Settle_Polls is reported gone. Heard_From is kept,
      --  so a controller's first interrupt is reported once, at boot.

      for K in Objects'Range loop
         if Objects (K).Active then
            Remove_Object (K, Stop_Polling => False, Detach_Object => True);
         end if;
      end loop;

      for I in Controller_Index loop
         for Port in 1 .. Port_Count loop
            Before (I, Port) := Devices (I, Port);
            Pending (I, Port) := Devices (I, Port).Present;
         end loop;
      end loop;
      Settling := Settle_Polls;

      Poll_Armed := False;
      Start_Controllers;
      Arm_Poll;
      Raise_Changed;
   end Restored;

   -----------------
   -- Same_Device --
   -----------------

   function Same_Device (Left, Right : Device_Record) return Boolean is
      use type Rose.USB.Descriptors.Device_Descriptor;
      use type Rose.USB.Descriptors.Configuration_Descriptor;
   begin
      return Left.Present and then Right.Present
        and then Left.Speed = Right.Speed
        and then Left.Device = Right.Device
        and then Left.Configuration = Right.Configuration;
   end Same_Device;

   ------------------------
   -- Service_Interrupts --
   ------------------------

   procedure Service_Interrupts is
   begin
      for I in Controller_Index loop
         if Live (I) then
            for Slot in USB_UHCI.Host.Interrupt_Slot loop
               declare
                  use USB_UHCI.Host;
                  State    : Interrupt_Endpoint renames
                               Interrupt_Endpoints (I, Slot);
                  Data     : Report_Buffer;
                  Length   : Natural;
                  Event    : Interrupt_Event;
               begin
                  if State.Used and then not State.Halted then
                     Controllers (I).Poll_Interrupt
                       (Slot, Data, Length, Event);

                     case Event is
                        when No_Report =>
                           null;
                        when Halted =>
                           State.Halted := True;
                           Raise_Signal (State.Signal);
                        when Report =>

                           --  With Max_Queued_Reports not taken, the
                           --  oldest is lost.

                           if State.Count = Max_Queued_Reports then
                              State.First :=
                                State.First mod Max_Queued_Reports + 1;
                              State.Count := State.Count - 1;
                           end if;

                           State.Reports
                             ((State.First - 1 + State.Count)
                              mod Max_Queued_Reports + 1) :=
                             (Length => Length, Data => Data);
                           State.Count := State.Count + 1;
                           Raise_Signal (State.Signal);
                     end case;
                  end if;
               end;
            end loop;
         end if;
      end loop;
   end Service_Interrupts;

   -----------------------------
   -- Signalled_While_Waiting --
   -----------------------------

   procedure Signalled_While_Waiting (Bits : Rose.Words.Word) is
      use type Rose.Words.Word;
   begin

      --  The poll's timer fired during a transfer, and the host's wait
      --  took its bit, which On_Poll never saw: Poll_Armed stayed set, so
      --  nothing set the timer again, and no plug or unplug was seen from
      --  then on (#2186). Poll_Armed says that the bit is the armed
      --  timer's, whose poll hasn't run. Raised again, the bit waits for
      --  the next receive, as the timer's own does (#1229): another wait
      --  takes it, and passes it here again, until the server's receive
      --  gives it to On_Poll.

      if Poll_Armed and then (Bits and 2 ** Poll_Signal_Bit) /= 0 then
         Raise_Signal (Poll_Signal);
      end if;
   end Signalled_While_Waiting;

   -----------------------
   -- Start_Controllers --
   -----------------------

   procedure Start_Controllers is
   begin

      --  None runs until it is started: Start waits, and an interrupt
      --  that comes meanwhile services every running controller, so a
      --  later one must not still say that it runs.

      Running := (others => False);

      if Present /= (Controller_Index => False) then
         USB_UHCI.Host.Map_Pages;
      end if;

      for I in Controller_Index loop
         Pools (I) := Empty_Pool;
         for Port in 1 .. Port_Count loop
            Devices (I, Port) := (others => <>);
         end loop;

         if Present (I) then
            USB_UHCI.Host.Start (Controllers (I), I, Running (I));
            if not Running (I) then
               Put_Line ("usb-uhci: controller " & Image (Natural (I))
                         & " did not start");
            end if;
         end if;
      end loop;
   end Start_Controllers;

   ------------------------
   -- Start_Interrupt_In --
   ------------------------

   overriding procedure Start_Interrupt_In
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Signal   : Rose.Capabilities.Capability)
   is
      Device     : constant Device_Record := Device_Of (Item);
      Descriptor : constant Rose.USB.Descriptors.Endpoint_Descriptor :=
                     Endpoint_Of (Item, Endpoint, 3, True);
      Index      : Object_Index := Object_Index'First;
   begin
      for K in Objects'Range loop
         if Objects (K)'Address = Item'Address then
            Index := K;
         end if;
      end loop;

      --  A second call replaces the signal.

      for Slot in USB_UHCI.Host.Interrupt_Slot loop
         declare
            State : Interrupt_Endpoint renames
                      Interrupt_Endpoints (Item.Index, Slot);
         begin
            if State.Used and then State.Object = Index
              and then Natural (State.Endpoint) = Endpoint
            then
               Rose.System_Calls.Delete_Cap (State.Signal);
               State.Signal := Signal;
               return;
            end if;
         end;
      end loop;

      for Slot in USB_UHCI.Host.Interrupt_Slot loop
         if not Interrupt_Endpoints (Item.Index, Slot).Used
           and then Controllers (Item.Index).Is_Free (Slot)
         then
            Interrupt_Endpoints (Item.Index, Slot) :=
              (Used     => True,
               Object   => Index,
               Endpoint => Descriptor.Address,
               Signal   => Signal,
               others   => <>);
            Controllers (Item.Index).Start_Interrupt
              (Slot            => Slot,
               Address         => Device.Address,
               Speed           => Device.Speed,
               Endpoint        => Descriptor.Address,
               Max_Packet_Size =>
                 Natural'Max (1, Natural (Descriptor.Max_Packet_Size)),
               Interval        =>
                 Natural'Max (1, Natural (Descriptor.Interval)));
            return;
         end if;
      end loop;

      raise Device_Error with "usb-uhci: no room to poll the endpoint";
   end Start_Interrupt_In;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ------------------
   -- Take_Reports --
   ------------------

   overriding procedure Take_Reports
     (Item     : in out Device_Object;
      Endpoint : Natural;
      Reports  : out Ada.Streams.Stream_Element_Array;
      Last     : out Ada.Streams.Stream_Element_Offset)
   is
      use Ada.Streams;
      Device : constant Device_Record := Device_Of (Item);
      pragma Unreferenced (Device);
      State  : Interrupt_Endpoint renames
                 Interrupt_Endpoints
                   (Item.Index, Find_Interrupt (Item, Endpoint));
   begin
      Last := Reports'First - 1;

      if State.Halted and then State.Count = 0 then
         raise Device_Error with "usb-uhci: the endpoint has halted";
      end if;

      while State.Count > 0 loop
         declare
            Report : Queued_Report renames State.Reports (State.First);
         begin
            exit when Last + Stream_Element_Offset (Report.Length) + 1
              > Reports'Last;
            Last := Last + 1;
            Reports (Last) := Stream_Element (Report.Length);
            for I in 1 .. Report.Length loop
               Last := Last + 1;
               Reports (Last) := Stream_Element (Report.Data (I));
            end loop;
         end;
         State.First := State.First mod Max_Queued_Reports + 1;
         State.Count := State.Count - 1;
      end loop;
   end Take_Reports;

   ------------------------
   -- Usb_Controller_Cap --
   ------------------------

   overriding function Usb_Controller_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability
   is (Usb_Controller_Server.Cap_Of (Context, Item));

   --------------------
   -- Usb_Device_Cap --
   --------------------

   overriding function Usb_Device_Cap
     (Item : in out Device_Object)
      return Rose.Capabilities.Capability
   is (Usb_Device_Server.Cap_Of (Context, Item));

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Context, The_Restorable'Access));

      for I in Controller_Index loop
         Boolean'Write (Stream, Present (I));
         Boolean'Write (Stream, Registered (I));
         if Registered (I) then
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Rose.Interfaces.Devices.Interrupt_Handler.Server
                 .Identifier_Of (Context, Interrupts (I)'Access));
            if Ack_Caps (I) /= Rose.Capabilities.Null_Capability then
               Named.Add (Acknowledge_Name (I), Ack_Caps (I));
            end if;
         end if;
      end loop;

      --  The new version reports this one's interfaces gone (#2012).

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Usb_Controller_Server.Identifier_Of
           (Context, The_Controller'Access));
      Rose.Words.Word_32'Write (Stream, Next_Key);

      declare
         Count : Natural := 0;
      begin
         for K in Objects'Range loop
            if Objects (K).Active then
               Count := Count + 1;
            end if;
         end loop;
         Natural'Write (Stream, Count);
         for K in Objects'Range loop
            if Objects (K).Active then
               Rose.Words.Word_32'Write (Stream, Objects (K).Key);
            end if;
         end loop;
      end;

      if Changed_Signal /= Rose.Capabilities.Null_Capability then
         Named.Add (Changed_Name, Changed_Signal);
      end if;
   end Write_State;

end USB_UHCI.Server;
