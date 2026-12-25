with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls.Client;
with Rose.Words;                       use Rose.Words;

with Rose.Devices.PCI;
with Rose.Interfaces.Devices.Interrupt_Handler.Server;
with Rose.Interfaces.Devices.Pci_Bus.Client;
with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Storage.Block_Array.Server;
with Rose.Interfaces.Entropy.Timings.Server;
with Rose.Devices.Port_IO;

with Rose.Console_IO;

with ATA.Commands;
with ATA.DMA;
with ATA.Drives;
with ATA.Timings;

package body ATA.Server is

   --  The drives' Block_Array and the channels' interrupts are idle's
   --  generated servers (#2126). Block_Array is instanced: a cap's
   --  identifier is its drive's index. Interrupt_Handler is instanced
   --  too, with Primary_Interrupt and Secondary_Interrupt.

   ATA_Native_0    : constant Rose.Words.Word_8 := 2#0000_0001#;
   ATA_Native_1    : constant Rose.Words.Word_8 := 2#0000_0100#;

   package PCI_Bus renames Rose.Interfaces.Devices.Pci_Bus.Client;
   package PCI_Device renames Rose.Interfaces.Devices.Pci_Device.Client;
   package Block_Array renames Rose.Interfaces.Storage.Block_Array;
   package Interrupt_Handler renames Rose.Interfaces.Devices.Interrupt_Handler;

   type Vendor_Device_Record is
      record
         Vendor : Rose.Words.Word_32;
         Device : Rose.Words.Word_32;
      end record;

   Known_Devices : constant array (Positive range <>) of
     Vendor_Device_Record :=
       (1 => (16#8086#, 16#7111#),
        2 => (16#8086#, 16#7010#));

   Context : Rose.Server.Server_Context;

   function Owns (Id : Rose.Objects.Capability_Identifier) return Boolean;
   --  True if Id is the index of a drive that Identify found. The
   --  generated server refuses a call for any other with Invalid_Object:
   --  a bound cap is made by the kernel, not by ata, so it can name a
   --  drive that isn't there (#2125).

   function Drive_Of
     (Id : Rose.Objects.Capability_Identifier)
      return ATA.Drives.ATA_Drive
   is (ATA.Drives.Get (ATA.Drives.ATA_Drive_Index (Id)));
   --  Only called for an identifier that Owns accepts.

   procedure Declare_Get_Interface;
   --  Register the generic Get_Interface endpoint, and declare the
   --  drives' Block_Array members on it.

   procedure Register_Interrupt
     (IRQ_Cap    : Rose.Capabilities.Capability;
      Identifier : Rose.Objects.Capability_Identifier);
   --  Give IRQ_Cap a cap to Handle_Interrupt with Identifier.

   --  The handlers

   procedure Get_Parameters
     (Id          : Rose.Objects.Capability_Identifier;
      Block_Count : out Block_Array.Block_Address_Type;
      Block_Size  : out Block_Array.Block_Size_Type);

   procedure Read_Blocks
     (Id     : Rose.Objects.Capability_Identifier;
      Start  : Block_Array.Block_Address_Type;
      Count  : Natural;
      Blocks : out System.Storage_Elements.Storage_Array);

   procedure Write_Blocks
     (Id     : Rose.Objects.Capability_Identifier;
      Start  : Block_Array.Block_Address_Type;
      Count  : Natural;
      Blocks : System.Storage_Elements.Storage_Array);

   procedure Flush
     (Id : Rose.Objects.Capability_Identifier);

   procedure Handle_Interrupt
     (Id   : Rose.Objects.Capability_Identifier;
      Code : Rose.Words.Word);

   procedure Take_Timings
     (Id     : Rose.Objects.Capability_Identifier;
      Buffer : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset);
   --  The completions' timings, for the random driver, through
   --  Entropy.Timings (ADR 0016, section 4; #1875).

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      Next_Cap_Index : Positive := 1;

      Bus    : PCI_Bus.Pci_Bus_Client;
      Device : PCI_Device.Pci_Device_Client;
      Found  : Boolean := False;

      procedure Next (Cap : out Rose.Capabilities.Capability);

      ----------
      -- Next --
      ----------

      procedure Next (Cap : out Rose.Capabilities.Capability) is
      begin
         Cap :=
           Rose.System_Calls.Client.Get_Capability
             (Get_Cap_From_Set, (1 => Rose.Words.Word (Next_Cap_Index)));
         Next_Cap_Index := Next_Cap_Index + 1;
      end Next;

   begin

      Next (Console_Cap);
      Rose.Console_IO.Open (Console_Cap);
      Rose.Console_IO.Put_Line ("ata: creating server");

      Next (PCI_Cap);
      Next (Primary_IRQ_Cap);
      Next (Secondary_IRQ_Cap);

      Next (Command_0_Cap);
      Next (Control_0_Cap);
      Next (Data_0_Cap_8);
      Next (Data_0_Cap_Read_16);
      Next (Data_0_Cap_Write_16);

      --  Init gives no ports for channel 1, whose caps stay null, so the
      --  timer comes next (boot.yaml).

      Next (Set_Timeout_Cap);
      Next (BM_In_8_Cap);
      Next (BM_Out_8_Cap);
      Next (BM_Out_32_Cap);
      Next (DMA_Pages_Cap);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      PCI_Bus.Open (Bus, PCI_Cap);

      for Rec of Known_Devices loop
         Device := PCI_Bus.Find_Device (Bus, Rec.Vendor, Rec.Device, 0);
         Found := not PCI_Bus.Has_Error;
         exit when Found;
      end loop;

      if not Found then
         Rose.Console_IO.Put_Line
           ("ata: no devices");
      else
         Rose.Console_IO.Put_Line ("ata: probing PCI IDE devices");

         declare
            use Rose.Devices.PCI;
            Class_Word   : constant Word_32 :=
                             PCI_Device.Read_Config (Device, 2);
            Class_Id     : constant Word_8 := Byte_Of (Class_Word, R_Class);
            Sub_Class_Id : constant Word_8 :=
                             Byte_Of (Class_Word, R_Sub_Class);
            Prog_IF      : constant Word_8 := Byte_Of (Class_Word, R_Prog_IF);
            Is_IDE       : constant Boolean :=
                             Class_Id = PCI_Mass_Storage
                                 and then Sub_Class_Id = PCI_IDE;
            Has_Native_0 : constant Boolean :=
                             (Prog_IF and ATA_Native_0) /= 0;
            Has_Native_1 : constant Boolean :=
                             (Prog_IF and ATA_Native_1) /= 0;
            Base_DMA     : constant Word_32 :=
                             PCI_Device.Read_Config
                               (Device, Natural (R_BAR_4))
                               and PCI_Bar_IO_Mask;

         begin
            if not Is_IDE or else Has_Native_0 then
               Rose.Console_IO.Put_Line
                 ("found native IDE on channel 0");
            else
               Rose.Console_IO.Put_Line
                 ("found compatability IDE on channel 0");
               ATA.Drives.Initialize_Drive
                 (Index             => 0,
                  Command_Cap       => Command_0_Cap,
                  Control_Cap       => Control_0_Cap,
                  Data_Cap_8        => Data_0_Cap_8,
                  Data_Read_Cap_16  => Data_0_Cap_Read_16,
                  Data_Write_Cap_16 => Data_0_Cap_Write_16,
                  Base_DMA          => Base_DMA,
                  Is_Native         => False);
               ATA.Drives.Initialize_Drive
                 (Index             => 1,
                  Command_Cap       => Command_0_Cap,
                  Control_Cap       => Control_0_Cap,
                  Data_Cap_8        => Data_0_Cap_8,
                  Data_Read_Cap_16  => Data_0_Cap_Read_16,
                  Data_Write_Cap_16 => Data_0_Cap_Write_16,
                  Base_DMA          => Base_DMA,
                  Is_Native         => False);
               ATA.DMA.Initialize (Device);
            end if;

            if False then
               if not Is_IDE or else Has_Native_1 then
                  Rose.Console_IO.Put_Line
                    ("found native IDE on channel 1");
               else
                  Rose.Console_IO.Put_Line
                    ("found compatability IDE on channel 1");
                  ATA.Drives.Initialize_Drive
                    (Index               => 2,
                     Command_Cap         => Command_1_Cap,
                     Control_Cap         => Control_1_Cap,
                     Data_Cap_8          => Data_1_Cap_8,
                     Data_Read_Cap_16    => Data_1_Cap_Read_16,
                     Data_Write_Cap_16   => Data_1_Cap_Write_16,
                     Base_DMA            => Base_DMA,
                     Is_Native           => False);
               end if;
            end if;
         end;

      end if;

   end Create_Server;

   ---------------------------
   -- Declare_Get_Interface --
   ---------------------------

   procedure Declare_Get_Interface is
   begin

      --  Until #2126, init gave clients each drive's Block_Array on the
      --  generic Get_Interface endpoint, with the drive's index, and
      --  checkpoints made before then keep those caps. The endpoint is
      --  registered, so that a restored cap still names it (ADR 0080),
      --  and the drives' members are declared on it, so that a restored
      --  client binds the drive (ADR 0075). Nothing serves the endpoint
      --  itself.

      Rose.Server.Create_Anonymous_Endpoint
        (Rose.Interfaces.Get_Interface_Endpoint);
      Rose.Server.Declare_Members
        (Rose.Interfaces.Get_Interface_Endpoint,
         (Block_Array.Get_Parameters_Endpoint,
          Block_Array.Read_Blocks_Endpoint,
          Block_Array.Write_Blocks_Endpoint,
          Block_Array.Flush_Endpoint));
   end Declare_Get_Interface;

   -----------
   -- Flush --
   -----------

   procedure Flush
     (Id : Rose.Objects.Capability_Identifier)
   is
      Success : Boolean;
   begin
      ATA.Commands.Flush (Drive_Of (Id), Success);
      if not Success then
         Rose.Console_IO.Put_Line ("ata: flush failed");
      end if;
   end Flush;

   --------------------
   -- Get_Parameters --
   --------------------

   procedure Get_Parameters
     (Id          : Rose.Objects.Capability_Identifier;
      Block_Count : out Block_Array.Block_Address_Type;
      Block_Size  : out Block_Array.Block_Size_Type)
   is
      Drive : constant ATA.Drives.ATA_Drive := Drive_Of (Id);
   begin
      Block_Count := ATA.Drives.Block_Count (Drive);
      Block_Size := ATA.Drives.Block_Size (Drive);
   end Get_Parameters;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   procedure Handle_Interrupt
     (Id   : Rose.Objects.Capability_Identifier;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Code);
      use type Rose.Objects.Capability_Identifier;
   begin

      --  A command waits for its own interrupt in Wait_For_Interrupt
      --  (ATA.Drives), so one that arrives here came while no command
      --  was waiting.

      if Id = Primary_Interrupt then
         declare
            use ATA.Drives;
            Drive  : constant ATA_Drive :=
                       Get (ATA.Commands.Current_Selected_Drive);
            Status : constant ATA_Status :=
                       ATA_Status
                         (Rose.Devices.Port_IO.Port_In_8
                            (Data_8_Port (Drive), 7));
         begin
            if (Status and Status_Error) /= 0 then
               Rose.Console_IO.Put ("IRQ: primary: status=");
               Rose.Console_IO.Put (Rose.Words.Word_8 (Status));
               Rose.Console_IO.Put ("; error = ");
               Rose.Console_IO.Put
                 (Rose.Devices.Port_IO.Port_In_8
                    (Data_8_Port (Drive), 1));
               Rose.Console_IO.New_Line;
               Log (Drive, "error detected after interrupt");
            end if;
         end;
      else
         Rose.Console_IO.Put_Line ("secondary interrupt");
      end if;
   end Handle_Interrupt;

   ----------
   -- Owns --
   ----------

   function Owns (Id : Rose.Objects.Capability_Identifier) return Boolean is
      use type Rose.Objects.Capability_Identifier;
   begin
      return Id <= Rose.Objects.Capability_Identifier
                     (ATA.Drives.ATA_Drive_Index'Last)
        and then ATA.Drives.Is_Listening (Drive_Of (Id));
   end Owns;

   -----------------
   -- Read_Blocks --
   -----------------

   procedure Read_Blocks
     (Id     : Rose.Objects.Capability_Identifier;
      Start  : Block_Array.Block_Address_Type;
      Count  : Natural;
      Blocks : out System.Storage_Elements.Storage_Array)
   is
      Drive   : constant ATA.Drives.ATA_Drive := Drive_Of (Id);
      Success : Boolean;
   begin
      if Count = 0 then
         return;
      end if;

      for I in 1 .. 3 loop
         ATA.Commands.Read_Sectors
           (Drive   => Drive,
            Address => Start,
            Count   => Count,
            Sectors => Blocks,
            Success => Success);
         exit when Success;
         if I = 1 then
            Rose.Console_IO.Put_Line ("ata: read failed: retrying");
         elsif I = 2 then
            Rose.Console_IO.Put_Line ("ata: read failed: resetting");
            ATA.Drives.Reset (Drive);
         else
            Rose.Console_IO.Put_Line ("ata: read failed: giving up");
         end if;
      end loop;
   end Read_Blocks;

   ------------------------
   -- Register_Interrupt --
   ------------------------

   procedure Register_Interrupt
     (IRQ_Cap    : Rose.Capabilities.Capability;
      Identifier : Rose.Objects.Capability_Identifier)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, IRQ_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Server.Create_Endpoint
           (Interrupt_Handler.Handle_Interrupt_Endpoint, Identifier));
      Rose.System_Calls.Invoke_Capability (Params);
   end Register_Interrupt;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Block_Array.Server.Create_Server
        (Server_Context => Context,
         Get_Parameters => Get_Parameters'Access,
         Read_Blocks    => Read_Blocks'Access,
         Write_Blocks   => Write_Blocks'Access,
         Flush          => Flush'Access,
         Instanced      => True);
      Block_Array.Server.Set_Owns (Owns'Access);

      Interrupt_Handler.Server.Attach_Interface
        (Server_Context   => Context,
         Handle_Interrupt => Handle_Interrupt'Access,
         Instanced        => True);

      Register_Interrupt (Primary_IRQ_Cap, Primary_Interrupt);
      Register_Interrupt (Secondary_IRQ_Cap, Secondary_Interrupt);

      Rose.Interfaces.Entropy.Timings.Server.Attach_Interface
        (Server_Context => Context,
         Take           => Take_Timings'Access);

      Declare_Get_Interface;

      Rose.Server.Start_Server (Context);
   end Start_Server;

   ------------------
   -- Take_Timings --
   ------------------

   procedure Take_Timings
     (Id     : Rose.Objects.Capability_Identifier;
      Buffer : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
   is
      pragma Unreferenced (Id);
   begin
      ATA.Timings.Take (Buffer, Last);
   end Take_Timings;

   ------------------
   -- Write_Blocks --
   ------------------

   procedure Write_Blocks
     (Id     : Rose.Objects.Capability_Identifier;
      Start  : Block_Array.Block_Address_Type;
      Count  : Natural;
      Blocks : System.Storage_Elements.Storage_Array)
   is
      Drive   : constant ATA.Drives.ATA_Drive := Drive_Of (Id);
      Success : Boolean;
   begin

      --  A CD drive is read-only. A bound cap can still ask it to write,
      --  since the kernel makes the cap, not ata (#2125).

      if ATA.Drives.Is_Atapi (Drive) then
         Rose.Server.Fail (Rose.Invocation.Invalid_Operation);
         return;
      elsif Count = 0 then
         return;
      end if;

      for I in 1 .. 3 loop
         ATA.Commands.Write_Sectors
           (Drive   => Drive,
            Address => Start,
            Count   => Count,
            Sectors => Blocks,
            Success => Success);
         exit when Success;
         if I = 1 then
            Rose.Console_IO.Put_Line ("ata: write failed: retrying");
         elsif I = 2 then
            Rose.Console_IO.Put_Line ("ata: write failed: resetting");
            ATA.Drives.Reset (Drive);
         else
            Rose.Console_IO.Put_Line ("ata: write failed: giving up");
         end if;
      end loop;
   end Write_Blocks;

end ATA.Server;
