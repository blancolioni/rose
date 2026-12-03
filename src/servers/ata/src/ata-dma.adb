with Rose.Capabilities;
with Rose.Console_IO;
with Rose.Devices.Port_IO;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.Words;

package body ATA.DMA is

   use System.Storage_Elements;
   use Rose.Words;

   package PCI_Device renames Rose.Interfaces.Devices.Pci_Device.Client;

   Buffer_Base : constant := 16#2_0000#;
   PRD_Base    : constant := 16#3_0000#;
   --  The DMA pages that boot.yaml gives the server, 20 to 30: the
   --  buffer, on a 64 KiB boundary, and the PRD table.

   BM_Command : constant Word_8 := 0;
   BM_Status  : constant Word_8 := 2;
   BM_PRD     : constant Word_8 := 4;
   --  The primary channel's bus-master registers, as offsets in BAR 4

   Command_Start     : constant Word_8 := 16#01#;
   Command_To_Memory : constant Word_8 := 16#08#;
   Status_Active     : constant Word_8 := 16#01#;
   Status_Error      : constant Word_8 := 16#02#;
   Status_Interrupt  : constant Word_8 := 16#04#;

   Have_DMA  : Boolean := False;
   Direction : Word_8 := 0;

   Buffer : Storage_Array (1 .. Max_Bytes)
     with Import, Address => System'To_Address (Buffer_Base);

   PRD_Address : Word_32
     with Import, Volatile, Address => System'To_Address (PRD_Base);
   PRD_Count   : Word_32
     with Import, Volatile, Address => System'To_Address (PRD_Base + 4);

   ---------------
   -- Available --
   ---------------

   function Available return Boolean is
   begin
      return Have_DMA;
   end Available;

   ----------------------
   -- Copy_From_Buffer --
   ----------------------

   procedure Copy_From_Buffer
     (To    : System.Address;
      Bytes : System.Storage_Elements.Storage_Count)
   is
      Target : Storage_Array (1 .. Bytes)
        with Import, Address => To;
   begin
      Target := Buffer (1 .. Bytes);
   end Copy_From_Buffer;

   --------------------
   -- Copy_To_Buffer --
   --------------------

   procedure Copy_To_Buffer
     (From  : System.Address;
      Bytes : System.Storage_Elements.Storage_Count)
   is
      Source : Storage_Array (1 .. Bytes)
        with Import, Address => From;
   begin
      Buffer (1 .. Bytes) := Source;
   end Copy_To_Buffer;

   ------------
   -- Finish --
   ------------

   function Finish return Boolean is
      Status : constant Word_8 :=
                 Rose.Devices.Port_IO.Port_In_8 (BM_In_8_Cap, BM_Status);
   begin
      Stop;

      if (Status and (Status_Error or Status_Active)) /= 0 then
         Rose.Console_IO.Put ("ata: dma status ");
         Rose.Console_IO.Put (Status);
         Rose.Console_IO.New_Line;
         return False;
      end if;

      return True;
   end Finish;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Device : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if BM_In_8_Cap = Rose.Capabilities.Null_Capability
        or else BM_Out_8_Cap = Rose.Capabilities.Null_Capability
        or else BM_Out_32_Cap = Rose.Capabilities.Null_Capability
        or else DMA_Pages_Cap = Rose.Capabilities.Null_Capability
      then
         Rose.Console_IO.Put_Line ("ata: no bus-master DMA caps; PIO");
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, DMA_Pages_Cap);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         Rose.Console_IO.Put_Line ("ata: can't map DMA pages; PIO");
         return;
      end if;

      declare
         Command : constant Word_32 :=
                     PCI_Device.Read_Config (Device, 1) and 16#0407#;
      begin
         if PCI_Device.Has_Error then
            Rose.Console_IO.Put_Line ("ata: can't read PCI command; PIO");
            return;
         end if;

         PCI_Device.Set_Command (Device, Command or 16#0005#);

         if PCI_Device.Has_Error then
            Rose.Console_IO.Put_Line ("ata: bus master refused; PIO");
            return;
         end if;
      end;

      Rose.Devices.Port_IO.Port_Out_8 (BM_Out_8_Cap, BM_Command, 0);
      Rose.Devices.Port_IO.Port_Out_8
        (BM_Out_8_Cap, BM_Status, Status_Error or Status_Interrupt);

      Have_DMA := True;
      Rose.Console_IO.Put_Line ("ata: bus-master DMA");
   end Initialize;

   -------------
   -- Prepare --
   -------------

   procedure Prepare
     (Write : Boolean;
      Bytes : System.Storage_Elements.Storage_Count)
   is
   begin
      --  A count of 0 is 64 KiB.  Bit 31 marks the table's last entry.

      PRD_Address := Buffer_Base;
      PRD_Count := Word_32 (Bytes mod 65536) or 16#8000_0000#;
      Direction := (if Write then 0 else Command_To_Memory);

      Rose.Devices.Port_IO.Port_Out_8 (BM_Out_8_Cap, BM_Command, Direction);
      Rose.Devices.Port_IO.Port_Out_32 (BM_Out_32_Cap, BM_PRD, PRD_Base);
      Rose.Devices.Port_IO.Port_Out_8
        (BM_Out_8_Cap, BM_Status, Status_Error or Status_Interrupt);
   end Prepare;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      Rose.Devices.Port_IO.Port_Out_8
        (BM_Out_8_Cap, BM_Command, Direction or Command_Start);
   end Start;

   ----------
   -- Stop --
   ----------

   procedure Stop is
   begin
      Rose.Devices.Port_IO.Port_Out_8 (BM_Out_8_Cap, BM_Command, Direction);
      Rose.Devices.Port_IO.Port_Out_8
        (BM_Out_8_Cap, BM_Status, Status_Error or Status_Interrupt);
   end Stop;

end ATA.DMA;
