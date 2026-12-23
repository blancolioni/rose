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

   procedure Check_Refused_Slot;
   --  Say whether a call to the refused request's slot fails as a call to
   --  a cap the probe doesn't hold does (#1983).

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
   --  Ask for The_Interrupt to be sent the controller's interrupt, and
   --  keep the cap that the reply gives, to acknowledge it with. False if
   --  the call fails or gives no cap.

   ------------------------
   -- Check_Refused_Slot --
   ------------------------

   procedure Check_Refused_Slot is
      use type Rose.Invocation.Invocation_Error;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Refused_Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Put_Line
        ("irq_probe test: a refused request leaves its slot empty: "
         & (if Params.Control.Flags (Rose.Invocation.Error)
              and then Params.Control.Error
                = Rose.Invocation.Invalid_Capability
            then "ok" else "FAIL"));
   end Check_Refused_Slot;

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

      --  If init refused the interrupt, its slot is empty, and the call
      --  fails (#1983).

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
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

      --  The console answering in its own slot says that the refused
      --  request moved nothing after it (#1983).

      if not Open_Console (Console_Writer_Cap) then
         return;
      end if;

      Put_Line ("irq_probe test: the console is cap 27, after 25 install"
                & " caps: ok");
      Check_Refused_Slot;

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
           ("irq_probe: asked for UHCI's interrupt, on line "
            & Image (Rose.Interfaces.Devices.Pci_Device.Client
                     .Interrupt_Line (PCI)));
      end;

      Rose.Server.Start_Server (Context);
   end Start;

end Irq_Probe.Server;
