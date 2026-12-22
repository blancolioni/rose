with Rose.Objects;
with Rose.Words;

with Rose.USB.Controllers;
with Rose.USB.Requests;

package USB_UHCI.Host is

   --  One UHCI controller: its registers, in I/O BAR 4, and its schedule,
   --  in the DMA pages, which are identity-mapped, so that an address in
   --  them is also the address to give the controller (#291). For
   --  controller N, the pages hold:
   --
   --    40000 + N * 1000  its frame list, of 1024 entries
   --    44000 + N * 1000  its queue heads and transfer descriptors
   --    48000 + N * 1000  the buffer of its control transfers
   --
   --  and 4C000 .. 5FFFF are left for interrupt and bulk transfers.
   --
   --  Every frame of the list starts at the controller's interrupt queue
   --  head, which links to its control queue head, and that to its bulk
   --  queue head. Only control transfers are made so far, one at a time;
   --  the other two queues are empty until the devices' processes use
   --  them (#1779, #1780).

   type UHCI_Controller is
     limited new Rose.USB.Controllers.Controller_Interface with private;

   type Interrupt_Hook is access procedure
     (Identifier : Rose.Objects.Capability_Identifier);

   procedure Set_Interrupt_Hook (Hook : Interrupt_Hook);
   --  Wait passes Hook each interrupt that comes while it waits, with the
   --  identifier of the cap it was sent to: the kernel sends an interrupt
   --  to whatever the process is receiving, and an interrupt that isn't
   --  acknowledged keeps its line masked.

   procedure Map_Pages;
   --  Map the DMA pages at their own addresses. Their mappings don't
   --  survive a restore, so this is done at start and when restored.

   procedure Start
     (Controller : in out UHCI_Controller;
      Index      : Controller_Index;
      Success    : out Boolean);
   --  Take the controller in slot Index from the BIOS, reset it and its
   --  bus, set up its schedule, and start it. Success is False if it
   --  won't reset or won't run.

   procedure Interrupted
     (Controller : in out UHCI_Controller;
      Status     : out Rose.Words.Word_16);
   --  Read the controller's status, and write it back, which clears it,
   --  so that the controller drops its interrupt line. Status is 0 if the
   --  interrupt wasn't the controller's.

   overriding function Port_Count
     (Controller : UHCI_Controller)
      return Natural;

   overriding procedure Read_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive;
      Connected  : out Boolean;
      Changed    : out Boolean);

   overriding procedure Reset_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive;
      Enabled    : out Boolean;
      Speed      : out Rose.USB.Speed_Type);

   overriding procedure Disable_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive);

   overriding procedure Control_Transfer
     (Controller      : in out UHCI_Controller;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Max_Packet_Size : Positive;
      Setup           : Rose.USB.Requests.Setup_Packet;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status);
   --  The transfer descriptors of a transfer are in the queue until it
   --  ends, and it is polled every 10 ms; it times out after a second.

   overriding procedure Wait
     (Controller   : in out UHCI_Controller;
      Milliseconds : Positive);
   --  Wait on the timer. Nothing else is received meanwhile but
   --  interrupts, which go to the hook that Set_Interrupt_Hook set.

private

   type UHCI_Controller is
     limited new Rose.USB.Controllers.Controller_Interface with
      record
         Index : Controller_Index := 0;
      end record;

end USB_UHCI.Host;
