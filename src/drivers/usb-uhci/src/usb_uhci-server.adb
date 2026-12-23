with Ada.Text_IO;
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
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

with Rose.USB.Enumeration;

with USB_UHCI.Host;

package body USB_UHCI.Server is

   use type Rose.Capabilities.Capability;
   use Rose.USB.Enumeration;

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
   Interrupts     : Interrupt_Array;
   Controllers    : Controller_Array;

   Present : Flag_Array := (others => False);
   --  The controller's slots hold a controller: init gave its requests

   Registered : Flag_Array := (others => False);
   --  The controller's interrupt is registered. Each line is registered
   --  once, for the first controller on it, and its interrupt object
   --  sees to every controller. The kernel keeps one message of a kind
   --  for an endpoint while the process is busy, so a second
   --  registration on the line would replace the first one's message,
   --  which would never be acknowledged, and the line would stay masked.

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

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's.

   Restorable_Id : Rose.Objects.Capability_Identifier := 0;
   Interrupt_Ids : Identifier_Array := (others => 0);

   procedure Acknowledge (Index : Controller_Index);
   --  Acknowledge controller Index's interrupt

   function Acknowledge_Name (Index : Controller_Index) return String
   is ("acknowledge-" & Character'Val (Character'Pos ('0') + Natural (Index)));
   --  Ack_Caps (Index), in the handover's named caps

   procedure Arm_Poll;
   --  Set the timer for the next poll, unless it is set already or there
   --  is no controller to poll

   procedure Check_Controllers;
   --  Read each running controller's status, and clear it, since any of
   --  them can have raised the interrupt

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

   procedure Register_IRQ (Index : Controller_Index);
   --  Register Interrupts (Index) for controller Index's interrupt, and
   --  keep the cap that acknowledges it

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
   -- Check_Controllers --
   -----------------------

   procedure Check_Controllers is
      use type Rose.Words.Word_16;
      Status : Rose.Words.Word_16;
   begin
      for I in Controller_Index loop
         if Running (I) then
            USB_UHCI.Host.Interrupted (Controllers (I), Status);

            if Status /= 0 and then not Heard_From (I) then
               Heard_From (I) := True;
               Put_Line ("usb-uhci: controller " & Image (Natural (I))
                         & ": its first interrupt");
            end if;
         end if;
      end loop;
   end Check_Controllers;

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

      if Taken_Over then
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Restorable'Access, Restorable_Id);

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
         Find_Controllers;
      end if;

      Start_Controllers;
      Arm_Poll;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ----------------------
   -- Find_Controllers --
   ----------------------

   procedure Find_Controllers is
      Count : Natural := 0;
      Lines : array (Controller_Index) of Natural := (others => 0);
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
               Lines (I) := PCI.Interrupt_Line;
               Put_Line
                 ("usb-uhci: controller " & Image (Natural (I))
                  & ": PCI bus " & Image (Natural (Location / 256))
                  & " slot " & Image (Natural (Location / 8 mod 32))
                  & " function " & Image (Natural (Location mod 8))
                  & ", interrupt line " & Image (Lines (I)));
            end;

            Registered (I) := True;
            for J in Controller_Index'First .. I - 1 loop
               if Registered (J) and then Lines (J) = Lines (I) then
                  Registered (I) := False;
               end if;
            end loop;

            if Registered (I) then
               Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
                 (Context, Interrupts (I)'Access);
               Register_IRQ (I);
            end if;
         end if;
      end loop;

      Put_Line ("usb-uhci: "
                & (if Count = 0 then "no" else Image (Count))
                & (if Count = 1 then " UHCI controller"
                   else " UHCI controllers"));
   end Find_Controllers;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Code);
   begin

      --  The line is shared, with the network card on QEMU, so the
      --  interrupt is often another device's. Each controller's status
      --  says whether it is that one's; writing it back clears it, and
      --  the controller drops the line. It is acknowledged either way, or
      --  the line stays masked for every process on it (#1965).

      Check_Controllers;
      Acknowledge (Item.Index);
   end Handle_Interrupt;

   ----------------
   -- Has_Device --
   ----------------

   function Has_Device (Index : Controller_Index) return Boolean is
      use type Rose.Words.Word_32;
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
            Check_Controllers;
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

   -------------
   -- On_Poll --
   -------------

   procedure On_Poll is
      Event  : Port_Event;
      Result : Setup_Result;
   begin
      Poll_Armed := False;

      for I in Controller_Index loop
         if Running (I) then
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
                        Put_Line (Where & Summary (Devices (I, Port)));
                     when Not_Attached =>
                        Put_Line (Where & "device not set up: "
                                  & Result_Text (Result));
                     when Detached =>
                        Put_Line (Where & "device unplugged");
                  end case;
               end;
            end loop;
         end if;
      end loop;

      Arm_Poll;
   end On_Poll;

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

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Words.Word_32;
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
      --  in again (ADR 0070, section 5).

      Poll_Armed := False;
      Start_Controllers;
      Arm_Poll;
   end Restored;

   -----------------------
   -- Start_Controllers --
   -----------------------

   procedure Start_Controllers is
   begin
      if Present /= (Controller_Index => False) then
         USB_UHCI.Host.Map_Pages;
      end if;

      for I in Controller_Index loop
         Running (I) := False;
         Heard_From (I) := False;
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

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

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
   end Write_State;

end USB_UHCI.Server;
