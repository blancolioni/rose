with Rose.Capabilities;

package ATA is

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 1;
   Get_Cap_From_Set    : constant Rose.Capabilities.Capability := 2;

   Console_Cap         : Rose.Capabilities.Capability;
   PCI_Cap             : Rose.Capabilities.Capability;
   Primary_IRQ_Cap     : Rose.Capabilities.Capability;
   Secondary_IRQ_Cap   : Rose.Capabilities.Capability;

   Command_0_Cap       : Rose.Capabilities.Capability;
   Control_0_Cap       : Rose.Capabilities.Capability;
   Data_0_Cap_8        : Rose.Capabilities.Capability;
   Data_0_Cap_Read_16  : Rose.Capabilities.Capability;
   Data_0_Cap_Write_16 : Rose.Capabilities.Capability;

   --  Init gives no ports for channel 1, which isn't used.

   Command_1_Cap       : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Control_1_Cap       : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Data_1_Cap_8        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Data_1_Cap_Read_16  : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Data_1_Cap_Write_16 : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;

   Set_Timeout_Cap     : Rose.Capabilities.Capability;

   --  Bus-master DMA (#1233): BAR 4's ports, and the DMA pages.  Null if
   --  init has no IDE controller to give them for.

   BM_In_8_Cap         : Rose.Capabilities.Capability;
   BM_Out_8_Cap        : Rose.Capabilities.Capability;
   BM_Out_32_Cap       : Rose.Capabilities.Capability;
   DMA_Pages_Cap       : Rose.Capabilities.Capability;

   --  The identifiers of the channels' caps to Handle_Interrupt
   --  (Devices.Interrupt_Handler, #2126).

   Primary_Interrupt   : constant := 0;
   Secondary_Interrupt : constant := 1;

end ATA;
