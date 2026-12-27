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
   --    4C000 + N * 1000  its interrupt IN endpoints: a queue head, a
   --                      transfer descriptor and a 64-byte buffer each
   --    50000 + N * 1000  the transfer descriptors of a bulk transfer
   --    54000 + N * 1000  the buffer of a bulk transfer
   --
   --  and 58000 .. 5FFFF are left.
   --
   --  The schedule is a tree of interrupt queue heads, one for each
   --  interval of 1, 2, 4, 8, 16 and 32 frames (#1778). Frame F starts
   --  at the queue head of the largest of those intervals that divides
   --  F, each links to the next smaller, and the one of every frame to
   --  the control queue head, and that to the bulk queue head. An
   --  interrupt endpoint's own queue head goes after the head of its
   --  interval, rounded down, so that it is polled once in that many
   --  frames. Control and bulk transfers are made one at a time, and
   --  return when they are over.

   type UHCI_Controller is
     limited new Rose.USB.Controllers.Controller_Interface with private;

   Max_Interrupt_Endpoints : constant := 8;
   --  The interrupt IN endpoints polled on one controller at once

   type Interrupt_Slot is range 1 .. Max_Interrupt_Endpoints;

   Max_Report_Length : constant := 64;
   --  The longest packet of a full-speed interrupt endpoint

   subtype Report_Buffer is Rose.USB.Byte_Array (1 .. Max_Report_Length);

   type Interrupt_Event is (No_Report, Report, Halted);
   --  What Poll_Interrupt found: nothing yet, a report, or an endpoint
   --  that failed, which is no longer polled

   type Interrupt_Hook is access procedure
     (Identifier : Rose.Objects.Capability_Identifier);

   procedure Set_Interrupt_Hook (Hook : Interrupt_Hook);
   --  Wait passes Hook each interrupt that comes while it waits, with the
   --  identifier of the cap it was sent to: the kernel sends an interrupt
   --  to whatever the process is receiving, and an interrupt that isn't
   --  acknowledged keeps its line masked.

   type Signal_Hook is access procedure (Bits : Rose.Words.Word);

   procedure Set_Signal_Hook (Hook : Signal_Hook);
   --  Wait passes Hook the signal bits besides its own that came while it
   --  waited, once it has stopped receiving. The kernel sends all of the
   --  process's raised bits in one message, so the server's own timers
   --  can fire during a wait, as they do during a client's transfer, and
   --  their bits come to Wait. It used to drop them, and a server that
   --  re-arms its timer only when the bit arrives never heard from that
   --  timer again (#2186).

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

   function Is_Started (Controller : UHCI_Controller) return Boolean;
   --  Whether Start has started the controller since the machine was
   --  last reset, and so mapped the DMA pages: whether it has the
   --  interrupts that Start enables. A restored usb-uhci still says
   --  that its controllers are running, but the machine has been
   --  reset, and the DMA pages are gone, until Restored starts them
   --  again; an interrupt or a poll can come first (#2229). The BIOS
   --  polls the controllers it uses, and enables none of their
   --  interrupts.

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
   --  interrupts, which go to the hook that Set_Interrupt_Hook set, and
   --  other signals, which go to the hook that Set_Signal_Hook set when
   --  the wait is over.

   procedure Bulk_Transfer
     (Controller      : in out UHCI_Controller;
      Address         : Rose.USB.Device_Address;
      Endpoint        : Rose.Words.Word_8;
      Max_Packet_Size : Positive;
      Toggle          : in out Natural;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status);
   --  Move Data to or from the bulk endpoint whose address is Endpoint
   --  (bEndpointAddress: IN if bit 7 is set) of the full-speed device at
   --  Address: all of Data for OUT, and up to Data'Length bytes for IN,
   --  which a short packet ends. Length is how many bytes moved. Toggle
   --  is the endpoint's data toggle, 0 or 1, which the transfer leaves
   --  as the next transfer needs it. Data is at most Max_Bulk_Length
   --  bytes. Polled every 10 ms, for five seconds at most.

   Max_Bulk_Length : constant := 4096;

   procedure Start_Interrupt
     (Controller      : in out UHCI_Controller;
      Slot            : Interrupt_Slot;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Endpoint        : Rose.Words.Word_8;
      Max_Packet_Size : Positive;
      Interval        : Positive);
   --  Poll the interrupt IN endpoint Endpoint of the device at Address,
   --  once every Interval frames, rounded down to 1, 2, 4, 8, 16 or 32,
   --  with Slot's queue head and transfer descriptor. Slot must be free.

   procedure Stop_Interrupt
     (Controller : in out UHCI_Controller;
      Slot       : Interrupt_Slot);
   --  Stop polling Slot's endpoint, and free Slot, once the controller
   --  is done with its queue head. Nothing happens if Slot is free.

   function Is_Free
     (Controller : UHCI_Controller;
      Slot       : Interrupt_Slot)
      return Boolean;

   procedure Poll_Interrupt
     (Controller : in out UHCI_Controller;
      Slot       : Interrupt_Slot;
      Data       : out Report_Buffer;
      Length     : out Natural;
      Event      : out Interrupt_Event);
   --  See whether Slot's endpoint has sent a report since the last poll.
   --  If it has, Data (1 .. Length) is the report, and the endpoint is
   --  polled again. If its transfer failed, as when the device stalls
   --  it or has gone, it is Halted, and no longer polled; its slot stays
   --  in use until Stop_Interrupt.

private

   type Slot_State is
      record
         Used     : Boolean := False;
         Running  : Boolean := False;
         Interval : Positive := 1;
         Toggle   : Rose.Words.Word_32 := 0;
      end record;

   type Slot_Array is array (Interrupt_Slot) of Slot_State;

   type UHCI_Controller is
     limited new Rose.USB.Controllers.Controller_Interface with
      record
         Index : Controller_Index := 0;
         Slots : Slot_Array;
      end record;

end USB_UHCI.Host;
