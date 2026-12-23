with Ada.Streams;

with Rose.Words;

package E1000.Device is

   --  The card itself: its registers, mapped at Register_Window, and its
   --  two rings of legacy descriptors in the DMA pages, which are
   --  identity-mapped, so that an address in them is also the address to
   --  give the card (#291).
   --
   --  The pages hold, in order:
   --    60000 .. 600FF  the receive ring: 16 descriptors
   --    60100 .. 6017F  the transmit ring: 8 descriptors
   --    61000 .. 68FFF  sixteen receive buffers of 2 KiB
   --    69000 .. 6CFFF  eight transmit buffers of 2 KiB
   --
   --  The card owns the receive descriptors from its head to the tail
   --  that this driver writes, less one, and the transmit descriptors from
   --  its head to this driver's tail. Each descriptor has its own buffer.

   Max_Frame_Size : constant := 1514;

   type Model is (I82540, I82541);
   --  The two differ, for this driver, only in how the EEPROM read
   --  register (EERD) is laid out.

   procedure Map_Pages;
   --  Map the DMA pages at their own addresses. Their mappings don't
   --  survive a restore, so this is done at start and when restored.

   procedure Map_Registers
     (Memory  : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_32;
      Success : out Boolean);
   --  Map the card's memory BAR, which Memory grants, at Register_Window.
   --  Offset is where the BAR starts in its first page. Like the DMA
   --  pages, this is done at start and when restored.

   procedure Start
     (Kind    : Model;
      Success : out Boolean);
   --  Reset the card, find its address, set up both rings, give the card
   --  every receive buffer, and enable the interrupts that the driver
   --  takes. Success is False if the card doesn't come out of reset, or
   --  has no address: it is then left reset, with its interrupts masked.

   function MAC_Address return Rose.Words.Word_64;
   --  The card's address, the first byte on the wire in bits 47 .. 40

   function Link_Up return Boolean;
   --  The link bit of the card's status

   procedure Interrupted
     (Ours         : out Boolean;
      Link_Changed : out Boolean);
   --  Read the interrupt cause, which acknowledges the card's interrupt,
   --  so that it drops its line, and take back the transmit buffers that
   --  it has finished with. Ours is False if no cause that the driver
   --  enabled is set: the line is shared (#1965), and another device
   --  raised it. Link_Changed is True if the link went up or down.

   function Frame_Waiting return Boolean;
   --  True if the card has put a frame in a receive buffer that hasn't
   --  been taken.

   procedure Send
     (Frame : Ada.Streams.Stream_Element_Array;
      Sent  : out Boolean);
   --  Queue Frame to send. Sent is False if it is empty or longer than
   --  Max_Frame_Size, or if every transmit buffer is in use.

   procedure Receive
     (Frame : out Ada.Streams.Stream_Element_Array;
      Last  : out Ada.Streams.Stream_Element_Offset);
   --  Take the oldest frame waiting, and give its buffer back to the
   --  card. Never waits: Last is Frame'First - 1 if no frame is waiting,
   --  or if the card marked the frame as bad, which is dropped. A frame
   --  longer than Frame is cut short.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  The driver's side of the card, for a new version (#1094): where it
   --  is in each ring, and the card's address and model. The rings
   --  themselves are in the DMA pages, which the new version maps, and
   --  the card goes on using.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  The same, as the old version wrote it.

end E1000.Device;
