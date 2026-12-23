with Rose.Capabilities;

package E1000 is

   --  The driver for the Intel 8254x network cards (#1760): the 82540EM,
   --  which QEMU and Bochs emulate, and the 82541PI and 82541GI, the
   --  Intel PRO/1000 GT Desktop card. It serves Network_Device, through
   --  the card's registers in memory BAR 0.

   pragma Pure (E1000);

   use type Rose.Capabilities.Capability;

   --  The caps of e1000.driver, in its order, after the command's own two
   --  (1 is its Process, 2 its endpoint, #1094).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 4;
   DMA_Pages_Cap       : constant Rose.Capabilities.Capability := 5;

   Card_Count : constant := 3;
   type Card_Index is range 0 .. Card_Count - 1;
   --  The cards that e1000.driver asks for, in its order: the 82540EM
   --  (8086 100E), the 82541PI (8086 107C) and the 82541GI (8086 1076).
   --  Each has three caps: the device, its memory BAR 0, and its
   --  interrupt. Without that card, init refuses all three, and their
   --  slots are empty (#1983). The driver takes the first card it has.

   First_Card_Cap : constant := 6;
   Caps_Per_Card  : constant := 3;

   function PCI_Device_Cap
     (Card : Card_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Card_Cap + Caps_Per_Card * Natural (Card)));

   function Memory_Cap
     (Card : Card_Index)
      return Rose.Capabilities.Capability
   is (PCI_Device_Cap (Card) + 1);

   function Interrupt_Cap
     (Card : Card_Index)
      return Rose.Capabilities.Capability
   is (PCI_Device_Cap (Card) + 2);

   Console_Writer_Cap : constant Rose.Capabilities.Capability :=
                          First_Card_Cap + Caps_Per_Card * Card_Count;
   --  The persistent console, which the installer gives after the
   --  driver's own caps (Requires_Console): 15.

   First_DMA_Page : constant := 16#60#;
   DMA_Page_Count : constant := 16;
   --  The pages of device-pages in e1000.driver: 60000 to 6FFFF. ata has
   --  20 to 30, virtio_net 10 to 1F, usb-uhci 40 to 5F, and init's DMA
   --  test 9C and 9D.

   Register_Window : constant := 16#E000_0000#;
   --  Where the card's registers, its 128 KiB memory BAR, are mapped

end E1000;
