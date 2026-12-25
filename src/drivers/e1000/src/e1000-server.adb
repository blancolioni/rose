with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Entropy_Feeds;
with Rose.Objects;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Interrupt_Handler.Server;
with Rose.Interfaces.Devices.Network_Device.Server;
with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;

with E1000.Device;

package body E1000.Server is

   use Ada.Streams;
   use type Rose.Words.Word_32;

   --  One object is the card's Network_Device, which is Restorable, so
   --  that the card is started again after a restore. Another takes the
   --  card's interrupt.

   type Card_Object is limited new
     Rose.Interfaces.Devices.Network_Device.Server.Network_Device_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Network_Device_Cap
     (Item : in out Card_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Card_Object)
      return Rose.Capabilities.Capability;

   overriding function Mac_Address
     (Item : in out Card_Object)
      return Rose.Words.Word_64;

   overriding function Link_Up
     (Item : in out Card_Object)
      return Boolean;

   overriding procedure Notify
     (Item   : in out Card_Object;
      Signal : Rose.Capabilities.Capability);

   overriding procedure Send_Frame
     (Item  : in out Card_Object;
      Frame : Ada.Streams.Stream_Element_Array);

   overriding procedure Receive_Frame
     (Item  : in out Card_Object;
      Frame : out Ada.Streams.Stream_Element_Array;
      Last  : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Restored (Item : in out Card_Object);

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

   Frame_Not_Sent : exception;
   --  Send_Frame fails with this, which the stack treats as a frame lost
   --  on the wire

   Context       : aliased Rose.Server.Server_Context;
   The_Card      : aliased Card_Object;
   The_Interrupt : aliased Interrupt_Object;

   Has_Card : Boolean := False;
   --  The card is there, and started

   Card : Card_Index := Card_Index'First;
   --  Which of e1000.driver's cards it is, when Has_Card

   Kind : E1000.Device.Model := E1000.Device.I82540;
   --  The card's model, from its device identifier

   BAR_Offset : Rose.Words.Word_32 := 0;
   --  Where the card's BAR 0 starts in its first page

   Ack_Cap : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  The kernel masks the card's line, which is level-triggered, when
   --  it sends the interrupt, and this cap unmasks it (#295)

   Signal_Cap : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   --  The client's signal, from Notify

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  For the calls with buffers that the handover makes.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's, and carries on with the card.

   Network_Device_Id : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id     : Rose.Objects.Capability_Identifier := 0;
   Interrupt_Id      : Rose.Objects.Capability_Identifier := 0;

   Signal_Name      : constant String := "signal";
   Acknowledge_Name : constant String := "acknowledge";
   --  Signal_Cap and Ack_Cap, in the handover's named caps.

   --  The test of a test install (self-tests on the kernel's command
   --  line): an ARP request for QEMU's gateway, and another once the
   --  interrupt of the first reply has been acknowledged, so that the
   --  second reply shows that the line was unmasked.

   type Test_State is (Off, Waiting_First, Waiting_Second, Done);
   Test        : Test_State := Off;
   Send_Second : Boolean := False;

   procedure Acknowledge;
   --  Unmask the card's line. It does no harm when the line isn't
   --  masked, so Send_Frame and Receive_Frame do it too: if the kernel
   --  ever lost an interrupt message, the line would otherwise stay
   --  masked.

   procedure Enable_PCI;
   --  Switch on the card's memory space and bus mastering. Set_Command
   --  writes the whole command register, so both go in one call.

   function Find_Card return Boolean;
   --  Set Card, Kind and BAR_Offset for the first of e1000.driver's
   --  cards that the machine has, and return True, or return False if
   --  it has none: init refuses the requests of a card that isn't there,
   --  and their slots are empty (#1983).

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean;
   --  True if Name is a word of the kernel's command line

   function Map_Card return Boolean;
   --  Map the DMA pages and the card's registers

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console
   --  cap (E1000.Console_Writer_Cap)

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it: Text_IO
   --  keeps what it writes until a flush, and the driver never ends

   procedure Raise_Signal;
   --  Tell the client that a frame has arrived, or that the link changed

   procedure Register_IRQ;
   --  Register The_Interrupt for the card's interrupt, and keep the cap
   --  that acknowledges it

   procedure Run_Test;
   --  Take the frames waiting, and look for the replies of the test

   procedure Send_ARP_Request;
   --  Ask who has 10.0.2.2, QEMU's gateway, from 10.0.2.15

   procedure Start_Card (Found : Boolean);
   --  If Found, start the card. Publish Network_Device, as a fresh
   --  driver does: without a card, or if the card won't start, it is
   --  published all the same.

   -----------------
   -- Acknowledge --
   -----------------

   procedure Acknowledge is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Ack_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Ack_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Acknowledge;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Source_Service  : Rose.Capabilities.Capability;
      Device          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      Found : Boolean;
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  Its role Source_Service is random's Entropy.Source, which the
      --  install makes for it (ADR 0016, section 4; #1875), and which it
      --  sends the timings of the card's interrupts. It is null
      --  if random isn't installed.

      Rose.Entropy_Feeds.Open (Source_Service);

      --  Its other role is Cap_Set_Service: its own caps are
      --  install caps, in the slots that e1000.driver and the install
      --  put them in, which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      Found := Open_Console and then Find_Card;

      if Taken_Over then
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Card'Access, Restorable_Id);

         if Has_Card then

            --  The interrupt comes to Handle_Interrupt's endpoint, through
            --  the cap that the kernel copied from the old version, so
            --  this version needs the endpoint, but no cap of its own to
            --  it. The card and its rings are as the old version left
            --  them, in the DMA pages, which this version maps too, with
            --  the registers.

            Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
              (Context, The_Interrupt'Access, Interrupt_Id);
            Rose.Server.Create_Anonymous_Endpoint
              (Rose.Interfaces.Devices.Interrupt_Handler
                 .Handle_Interrupt_Endpoint);
            if not Map_Card then
               Put_Line ("e1000: could not map the card");
            end if;
         end if;

         Rose.Interfaces.Devices.Network_Device.Server.Attach
           (Context, The_Card'Access, Network_Device_Id);
      else
         Start_Card (Found);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Device :=
        Rose.Interfaces.Devices.Network_Device.Server.Cap_Of
          (Context, The_Card);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ----------------
   -- Enable_PCI --
   ----------------

   procedure Enable_PCI is
      Memory_Space : constant Rose.Words.Word_32 := 16#0002#;
      Bus_Master   : constant Rose.Words.Word_32 := 16#0004#;
      PCI : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;
   begin
      Rose.Interfaces.Devices.Pci_Device.Client.Open
        (PCI, PCI_Device_Cap (Card));
      PCI.Set_Command (Memory_Space or Bus_Master);
   end Enable_PCI;

   ---------------
   -- Find_Card --
   ---------------

   function Find_Card return Boolean is
      Device_82540 : constant Rose.Words.Word_32 := 16#100E#;
   begin
      for C in Card_Index loop
         declare
            PCI   : Rose.Interfaces.Devices.Pci_Device.Client
                      .Pci_Device_Client;
            Is_IO : Boolean;
            Base  : Rose.Words.Word_32;
            Size  : Rose.Words.Word_32;
         begin
            Rose.Interfaces.Devices.Pci_Device.Client.Open
              (PCI, PCI_Device_Cap (C));
            if PCI.Vendor_Id /= 0 then
               PCI.Get_Bar (0, Is_IO, Base, Size);
               if not Is_IO and then Size /= 0 then
                  Card := C;
                  Kind := (if PCI.Device_Id = Device_82540
                           then E1000.Device.I82540
                           else E1000.Device.I82541);
                  BAR_Offset := Base mod 4096;
                  return True;
               end if;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end loop;
      return False;
   end Find_Card;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item, Code);
      Ours, Link_Changed : Boolean;
   begin

      --  Reading the interrupt cause makes the card drop its line. If no
      --  cause that the driver enabled is set, another device on the
      --  line raised it (#1965), and there is nothing to do but unmask
      --  the line.

      E1000.Device.Interrupted (Ours, Link_Changed);

      if Ours then
         if Test in Waiting_First | Waiting_Second then
            Run_Test;
         elsif Link_Changed or else E1000.Device.Frame_Waiting then
            Raise_Signal;
         end if;
      end if;

      Acknowledge;

      --  When the card interrupted is a timing for random (#1875).

      if Ours then
         Rose.Entropy_Feeds.Note;
      end if;

      if Send_Second then
         Send_Second := False;
         Send_ARP_Request;
      end if;
   end Handle_Interrupt;

   ------------------
   -- Has_Argument --
   ------------------

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean
   is
      use System.Storage_Elements;
      use type Rose.Words.Word;

      Header_Size : constant := 8;
      --  A tag starts with its type and its size, each four bytes. The
      --  command line's text follows, ending with a zero byte.

      Tag    : Storage_Array (1 .. 512) := (others => 0);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Storage_Count;
      Start  : Storage_Offset;
   begin
      Rose.System_Calls.Initialize_Send (Params, Command_Line);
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

   ---------------------------
   -- Interrupt_Handler_Cap --
   ---------------------------

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Interrupt_Handler.Server.Cap_Of
         (Context, Item));

   -------------
   -- Link_Up --
   -------------

   overriding function Link_Up
     (Item : in out Card_Object)
      return Boolean
   is
      pragma Unreferenced (Item);
   begin
      return Has_Card and then E1000.Device.Link_Up;
   end Link_Up;

   -----------------
   -- Mac_Address --
   -----------------

   overriding function Mac_Address
     (Item : in out Card_Object)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Item);
   begin
      return (if Has_Card then E1000.Device.MAC_Address else 0);
   end Mac_Address;

   --------------
   -- Map_Card --
   --------------

   function Map_Card return Boolean is
      Mapped : Boolean;
   begin
      E1000.Device.Map_Pages;
      E1000.Device.Map_Registers (Memory_Cap (Card), BAR_Offset, Mapped);
      return Mapped;
   end Map_Card;

   ------------------------
   -- Network_Device_Cap --
   ------------------------

   overriding function Network_Device_Cap
     (Item : in out Card_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Network_Device.Server.Cap_Of
         (Context, Item));

   ------------
   -- Notify --
   ------------

   overriding procedure Notify
     (Item   : in out Card_Object;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      if Signal_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Signal_Cap);
      end if;
      Signal_Cap := Signal;

      if Has_Card and then E1000.Device.Frame_Waiting then
         Raise_Signal;
      end if;
   end Notify;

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
      Ada.Text_IO.Put_Line (Text);
      Ada.Text_IO.Flush;
   end Put_Line;

   ------------------
   -- Raise_Signal --
   ------------------

   procedure Raise_Signal is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Signal_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Signal_Cap);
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
         raise Rose.Replacement.Bad_State with "e1000: unknown format";
      end if;

      Boolean'Read (Stream, Has_Card);
      Rose.Objects.Capability_Identifier'Read (Stream, Network_Device_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      if Has_Card then
         Rose.Objects.Capability_Identifier'Read (Stream, Interrupt_Id);
         Card_Index'Read (Stream, Card);
         E1000.Device.Model'Read (Stream, Kind);
         Rose.Words.Word_32'Read (Stream, BAR_Offset);
         E1000.Device.Read_State (Stream);
      end if;

      Signal_Cap := Named.Cap (Signal_Name);
      Ack_Cap := Named.Cap (Acknowledge_Name);

      Taken_Over := True;
   end Read_State;

   -------------------
   -- Receive_Frame --
   -------------------

   overriding procedure Receive_Frame
     (Item  : in out Card_Object;
      Frame : out Ada.Streams.Stream_Element_Array;
      Last  : out Ada.Streams.Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
   begin
      if Has_Card then
         E1000.Device.Receive (Frame, Last);
         Acknowledge;
      else
         Last := Frame'First - 1;
      end if;
   end Receive_Frame;

   ------------------
   -- Register_IRQ --
   ------------------

   --  The kernel sends the interrupt to the Handle_Interrupt endpoint
   --  itself. Identifier 0 is the first object attached to the
   --  Interrupt_Handler server, which is The_Interrupt.

   procedure Register_IRQ is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Interrupt_Cap (Card));
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Server.Create_Endpoint
           (Rose.Interfaces.Devices.Interrupt_Handler
             .Handle_Interrupt_Endpoint));
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Ack_Cap := Params.Caps (0);
      else
         Put_Line ("e1000: no cap to acknowledge the interrupt");
      end if;
   end Register_IRQ;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Card_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Card_Object) is
      pragma Unreferenced (Item);
   begin

      --  The checkpoint has the driver, but not the card, which has been
      --  reset, nor the DMA pages and the registers' mapping, which are
      --  never saved (ADR 0007, section 6). The kernel registers the
      --  interrupt again itself.

      if Has_Card then
         Test := Off;
         Send_Second := False;
         Has_Card := Map_Card;
         if Has_Card then
            Enable_PCI;
            E1000.Device.Start (Kind, Has_Card);
         end if;
         if not Has_Card then
            Put_Line ("e1000: the card did not start");
         end if;
      end if;
   end Restored;

   --------------
   -- Run_Test --
   --------------

   procedure Run_Test is

      function Is_ARP_Reply (Frame : Stream_Element_Array) return Boolean
      is (Frame'Length >= 42
          and then Frame (Frame'First + 12 .. Frame'First + 13)
                   = (16#08#, 16#06#)
          and then Frame (Frame'First + 20 .. Frame'First + 21)
                   = (16#00#, 16#02#)
          and then Frame (Frame'First + 28 .. Frame'First + 31)
                   = (10, 0, 2, 2));
      --  An ARP reply from 10.0.2.2

      Frame : Stream_Element_Array (1 .. E1000.Device.Max_Frame_Size);
      Last  : Stream_Element_Offset;
   begin
      while E1000.Device.Frame_Waiting loop
         E1000.Device.Receive (Frame, Last);
         if Is_ARP_Reply (Frame (1 .. Last)) then
            case Test is
               when Waiting_First =>
                  Put_Line ("e1000 test: ARP reply from 10.0.2.2: ok");
                  Test := Waiting_Second;
                  Send_Second := True;
               when Waiting_Second =>
                  Put_Line
                    ("e1000 test: another reply after the acknowledge: ok");
                  Test := Done;
               when Off | Done =>
                  null;
            end case;
         end if;
      end loop;
   end Run_Test;

   ----------------------
   -- Send_ARP_Request --
   ----------------------

   procedure Send_ARP_Request is
      use type Rose.Words.Word_64;
      MAC   : constant Rose.Words.Word_64 := E1000.Device.MAC_Address;
      Frame : Stream_Element_Array (1 .. 60) := (others => 0);
      Sent  : Boolean;

      procedure Put_MAC (First : Stream_Element_Offset);
      --  The card's address, in Frame from First

      -------------
      -- Put_MAC --
      -------------

      procedure Put_MAC (First : Stream_Element_Offset) is
      begin
         for I in Stream_Element_Offset range 0 .. 5 loop
            Frame (First + I) :=
              Stream_Element (MAC / 2 ** Natural (8 * (5 - I)) mod 256);
         end loop;
      end Put_MAC;

   begin
      Frame (1 .. 6) := (others => 16#FF#);
      Put_MAC (7);
      Frame (13 .. 22) :=
        (16#08#, 16#06#,      --  ARP
         16#00#, 16#01#,      --  Ethernet
         16#08#, 16#00#,      --  IPv4
         6, 4,                --  the sizes of their addresses
         16#00#, 16#01#);     --  a request
      Put_MAC (23);
      Frame (29 .. 32) := (10, 0, 2, 15);
      Frame (39 .. 42) := (10, 0, 2, 2);

      E1000.Device.Send (Frame, Sent);
      if not Sent then
         Put_Line ("e1000 test: request sent: FAIL");
      end if;
   end Send_ARP_Request;

   ----------------
   -- Send_Frame --
   ----------------

   overriding procedure Send_Frame
     (Item  : in out Card_Object;
      Frame : Ada.Streams.Stream_Element_Array)
   is
      pragma Unreferenced (Item);
      Sent : Boolean := False;
   begin
      if Has_Card then
         E1000.Device.Send (Frame, Sent);
      end if;
      Acknowledge;
      if not Sent then
         raise Frame_Not_Sent;
      end if;
   end Send_Frame;

   ----------------
   -- Start_Card --
   ----------------

   procedure Start_Card (Found : Boolean) is
      Started : Boolean;
   begin
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Card'Access);

      --  Network_Device is published with or without a card, so that
      --  the installer, which waits for it, has one from each card's
      --  process. Without a card, its MAC address is 0, and it has no
      --  frames, and the installer gives net another card's (#1760).

      if not Found then
         Rose.Interfaces.Devices.Network_Device.Server.Publish
           (Context, The_Card'Access);
         return;
      end if;

      Started := Map_Card;
      if Started then
         Enable_PCI;
         E1000.Device.Start (Kind, Started);
      end if;

      if not Started then
         Put_Line ("e1000: the card did not start");
         Rose.Interfaces.Devices.Network_Device.Server.Publish
           (Context, The_Card'Access);
         return;
      end if;

      Has_Card := True;

      Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
        (Context, The_Interrupt'Access);
      Register_IRQ;
      Rose.Interfaces.Devices.Network_Device.Server.Publish
        (Context, The_Card'Access);

      if Has_Argument (Command_Line_Cap, "self-tests") then
         Put_Line ("e1000 test: card started: ok");
         Test := Waiting_First;
         Send_ARP_Request;
      end if;
   end Start_Card;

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

      Boolean'Write (Stream, Has_Card);
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Network_Device.Server.Identifier_Of
           (Context, The_Card'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Context, The_Card'Access));
      if Has_Card then
         Rose.Objects.Capability_Identifier'Write
           (Stream,
            Rose.Interfaces.Devices.Interrupt_Handler.Server.Identifier_Of
              (Context, The_Interrupt'Access));
         Card_Index'Write (Stream, Card);
         E1000.Device.Model'Write (Stream, Kind);
         Rose.Words.Word_32'Write (Stream, BAR_Offset);
         E1000.Device.Write_State (Stream);
      end if;

      if Signal_Cap /= Rose.Capabilities.Null_Capability then
         Named.Add (Signal_Name, Signal_Cap);
      end if;

      if Ack_Cap /= Rose.Capabilities.Null_Capability then
         Named.Add (Acknowledge_Name, Ack_Cap);
      end if;
   end Write_State;

end E1000.Server;
