with Ada.Text_IO;

with Rose.Invocation;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Interrupt_Handler.Server;
with Rose.Interfaces.Devices.Pci_Device.Client;

package body Irq_Probe.Server is

   type Interrupt_Object is
     new Rose.Interfaces.Devices.Interrupt_Handler.Server
       .Interrupt_Handler_Interface
     with null record;

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word);

   Context       : aliased Rose.Server.Server_Context;
   The_Interrupt : aliased Interrupt_Object;

   Ack_Cap : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  Unmasks the line, once every driver on it has acknowledged

   Count : Natural := 0;
   --  The interrupts so far. The checkpoint keeps it, so it goes on
   --  counting after a restore.

   function Open_Console
     (Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  Make the console that Cap writes to standard output, or return
   --  False if Cap gives none.

   procedure Put_Line (Text : String);
   --  Write Text and a new line, and flush it

   function Image (N : Natural) return String;
   --  N without a leading space

   function Register return Boolean;
   --  Register The_Interrupt for the controller's interrupt, and keep the
   --  cap that acknowledges it. False if the kernel refuses.

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item, Code);
      Params : aliased Rose.Invocation.Invocation_Record;
   begin

      --  The interrupt is almost always the network card's. A driver on
      --  a shared line acknowledges it either way, or the line stays
      --  masked for the other drivers on it (#1965).

      Count := Count + 1;
      if Count in 1 | 10 or else Count mod 100 = 0 then
         Put_Line ("irq_probe: " & Image (Count)
                   & (if Count = 1 then " interrupt" else " interrupts"));
      end if;

      Rose.System_Calls.Initialize_Send (Params, Ack_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Handle_Interrupt;

   -----------
   -- Image --
   -----------

   function Image (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   ---------------------------
   -- Interrupt_Handler_Cap --
   ---------------------------

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Interrupt_Handler.Server.Cap_Of
         (Context, Item));

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console
     (Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Cap);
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
      Ada.Text_IO.Put_Line (Text);
      Ada.Text_IO.Flush;
   end Put_Line;

   --------------
   -- Register --
   --------------

   function Register return Boolean is
      use type Rose.Capabilities.Capability;
      Params  : aliased Rose.Invocation.Invocation_Record;
      Handler : constant Rose.Capabilities.Capability :=
                  Rose.Server.Create_Endpoint
                    (Rose.Interfaces.Devices.Interrupt_Handler
                       .Handle_Interrupt_Endpoint);
   begin
      Rose.System_Calls.Initialize_Send (Params, Interrupt_Cap);
      Rose.System_Calls.Send_Cap (Params, Handler);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      --  A refused request leaves its slot empty, and a call to the empty
      --  slot comes back as it was sent, with the handler cap still in
      --  it, so only the kernel's reply, with the acknowledge cap, says
      --  that the interrupt is the probe's.

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Reply)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
        and then Params.Caps (0) /= Handler
      then
         Ack_Cap := Params.Caps (0);
         return True;
      else
         return False;
      end if;
   end Register;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      if not Open_Console (Console_Writer_Cap) then
         return;
      end if;

      Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
        (Context, The_Interrupt'Access);

      --  Without a controller, init refuses both of its requests, so
      --  there is no interrupt either, and the device is read only once
      --  the interrupt is the probe's.

      if not Register then
         Put_Line ("irq_probe: no interrupt to share");
         return;
      end if;

      declare
         PCI : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;
      begin
         Rose.Interfaces.Devices.Pci_Device.Client.Open (PCI, PCI_Device_Cap);
         Put_Line
           ("irq_probe: registered UHCI's interrupt, on line "
            & Image (Rose.Interfaces.Devices.Pci_Device.Client
                     .Interrupt_Line (PCI)));
      end;

      Rose.Server.Start_Server (Context);
   end Start;

end Irq_Probe.Server;
