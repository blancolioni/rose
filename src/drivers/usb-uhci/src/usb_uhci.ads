with Rose.Capabilities;

package USB_UHCI is

   --  usb-uhci runs every UHCI controller on the machine, up to four
   --  (ADR 0070, section 1, #1778). It takes each from the BIOS, sets up
   --  its schedule, polls its two root ports, and sets up each device
   --  that is plugged in, with the USB library (Rose.USB). It serves a
   --  Devices.USB_Device for each interface of each device, and reports
   --  them to usb, which offers them to the class processes (#2012).

   pragma Pure (USB_UHCI);

   Max_Controllers : constant := 4;

   type Controller_Index is range 0 .. Max_Controllers - 1;

   --  The caps of usb-uhci.driver, in its order, after the command's own
   --  two (1 is its Process, 2 its endpoint, #1094). A request that init
   --  refuses keeps its slot, which holds nothing, so these numbers hold
   --  whichever controllers the machine has (#1983).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;
   DMA_Pages_Cap       : constant Rose.Capabilities.Capability := 6;

   First_Controller_Cap : constant := 7;
   Caps_Per_Controller  : constant := 5;
   --  Each controller's requests, from First_Controller_Cap: pci-class,
   --  the registers in BAR 4 as 16-bit input, 16-bit output and 32-bit
   --  output ports, and pci-interrupt

   function PCI_Device_Cap
     (Index : Controller_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Controller_Cap + Caps_Per_Controller * Natural (Index)));

   function Port_In_16_Cap
     (Index : Controller_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Controller_Cap + Caps_Per_Controller * Natural (Index)
          + 1));

   function Port_Out_16_Cap
     (Index : Controller_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Controller_Cap + Caps_Per_Controller * Natural (Index)
          + 2));

   function Port_Out_32_Cap
     (Index : Controller_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Controller_Cap + Caps_Per_Controller * Natural (Index)
          + 3));

   function Interrupt_Cap
     (Index : Controller_Index)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability
         (First_Controller_Cap + Caps_Per_Controller * Natural (Index)
          + 4));

   Rescind_Cap         : constant Rose.Capabilities.Capability :=
                           Rose.Capabilities.Capability
                             (First_Controller_Cap
                              + Caps_Per_Controller * Max_Controllers);
   --  rescind-endpoint, after the controllers' requests: detaching an
   --  interface's object when its device goes rescinds its caps (ADR
   --  0070, section 4)

   Console_Writer_Cap  : constant Rose.Capabilities.Capability :=
                           Rose.Capabilities.Capability
                             (First_Controller_Cap
                              + Caps_Per_Controller * Max_Controllers + 1);
   --  The persistent console, which the installer gives after the
   --  program's own caps (Requires_USB): cap 28, after the 25 of
   --  usb-uhci.driver, more than init and exec kept before #1778. On a
   --  machine with one controller, init refuses the other three's
   --  fifteen requests, and the console keeps this slot all the same
   --  (#1983).

   USB_Registry_Cap    : constant Rose.Capabilities.Capability :=
                           Rose.Capabilities.Capability
                             (First_Controller_Cap
                              + Caps_Per_Controller * Max_Controllers + 2);
   --  usb's Devices.USB_Registry, which the installer gives after the
   --  console (Requires_USB, #2012)

   First_DMA_Page : constant := 16#40#;
   DMA_Page_Count : constant := 32;
   --  The pages of device-pages in usb-uhci.driver

end USB_UHCI;
