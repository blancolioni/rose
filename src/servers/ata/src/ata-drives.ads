--  with System.Storage_Elements;
with Rose.Devices.Block;
with Rose.Words;

package ATA.Drives is

   type ATA_Drive_Index is range 0 .. 3;

   type ATA_Status is new Rose.Words.Word_8;

   Status_Error      : constant ATA_Status := 16#01#;
   Status_DRQ        : constant ATA_Status := 16#08#;
   Status_Busy       : constant ATA_Status := 16#80#;

   type ATA_Drive is private;

   function Get (Index : ATA_Drive_Index) return ATA_Drive;

   function Is_Initialized (Drive : ATA_Drive) return Boolean;
   function Is_Listening (Drive : ATA_Drive) return Boolean;
   function Is_Dead (Drive : ATA_Drive) return Boolean;
   function Is_Master (Drive : ATA_Drive) return Boolean;
   function Is_Slave (Drive : ATA_Drive) return Boolean;
   function Is_Atapi (Drive : ATA_Drive) return Boolean;

   function Is_LBA48 (Drive : ATA_Drive) return Boolean;
   --  True if the drive takes 48-bit addresses (#325)

   function Has_DMA (Drive : ATA_Drive) return Boolean;
   --  True if the drive has DMA (identify word 49, bit 8, #1233)

   function Max_Multiple (Drive : ATA_Drive) return Natural;
   --  The most sectors the drive moves for one interrupt with READ and
   --  WRITE MULTIPLE (identify word 47), or 0 if it has neither.

   function Multiple (Drive : ATA_Drive) return Natural;
   --  The sectors for each interrupt that the drive was set to: 0 until
   --  SET MULTIPLE MODE has been tried, and 1 without multiple mode.

   procedure Set_Multiple
     (Drive : ATA_Drive;
      Count : Natural);

   function Drive_Index (Drive : ATA_Drive) return ATA_Drive_Index;

   function Command_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Control_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Data_8_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Data_16_Read_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Data_16_Write_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   procedure Reset
     (Drive : ATA_Drive);

   procedure Initialize_Drive
     (Index             : ATA_Drive_Index;
      Command_Cap       : Rose.Capabilities.Capability;
      Control_Cap       : Rose.Capabilities.Capability;
      Data_Cap_8        : Rose.Capabilities.Capability;
      Data_Read_Cap_16  : Rose.Capabilities.Capability;
      Data_Write_Cap_16 : Rose.Capabilities.Capability;
      Base_DMA          : Rose.Words.Word_32;
      Is_Native         : Boolean);

   function Get_Status (Drive : ATA_Drive) return ATA_Status;
   procedure Set_Status (Drive  : ATA_Drive;
                         Status : ATA_Status);

   function Get_Parameters_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Read_Block_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Write_Block_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Flush_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability;

   function Block_Size
     (Drive : ATA_Drive)
      return Rose.Devices.Block.Block_Size_Type;

   function Block_Count
     (Drive : ATA_Drive)
      return Rose.Devices.Block.Block_Address_Type;

   function Wait_For_Interrupt
     (Drive : ATA_Drive)
      return Boolean;

   procedure Log
     (Drive   : ATA_Drive;
      Message : String);

   procedure Set_Dead (Drive : ATA_Drive);

--     procedure Read_Block
--       (Index   : ATA_Drive_Index;
--        Address : Rose.Devices.Block.Block_Address_Type;
--        Buffer  : out System.Storage_Elements.Storage_Array);
--
--     procedure Write_Block
--       (Index   : ATA_Drive_Index;
--        Address : Rose.Devices.Block.Block_Address_Type;
--        Buffer  : System.Storage_Elements.Storage_Array);

private

   type ATA_Drive_Record is
      record
         Initialized        : Boolean := False;
         Listening          : Boolean := False;
         Dead               : Boolean := False;
         Native             : Boolean := False;
         Atapi              : Boolean := False;
         LBA48              : Boolean := False;
         DMA                : Boolean := False;
         Max_Multiple       : Natural := 0;
         Multiple           : Natural := 0;
         Index              : ATA_Drive_Index;
         Status             : ATA_Status := 0;
         Command_Cap        : Rose.Capabilities.Capability := 0;
         Control_Cap        : Rose.Capabilities.Capability := 0;
         Data_8_Cap         : Rose.Capabilities.Capability := 0;
         Data_16_Read_Cap   : Rose.Capabilities.Capability := 0;
         Data_16_Write_Cap  : Rose.Capabilities.Capability := 0;
         Base_DMA           : Rose.Words.Word_32           := 0;
         Block_Size         : Rose.Devices.Block.Block_Size_Type;
         Block_Count        : Rose.Devices.Block.Block_Address_Type;
         Get_Parameters_Cap : Rose.Capabilities.Capability := 0;
         Read_Block_Cap     : Rose.Capabilities.Capability := 0;
         Write_Block_Cap    : Rose.Capabilities.Capability := 0;
         Flush_Cap          : Rose.Capabilities.Capability := 0;
         Interrupt_Cap      : Rose.Capabilities.Capability := 0;
      end record;

   type ATA_Drive is access all ATA_Drive_Record;

   function Is_Master (Drive : ATA_Drive) return Boolean
   is (Drive.Index in 0 | 2);

   function Is_Slave (Drive : ATA_Drive) return Boolean
   is (Drive.Index in 1 | 3);

   function Is_Atapi (Drive : ATA_Drive) return Boolean
   is (Drive.Atapi);

   function Is_LBA48 (Drive : ATA_Drive) return Boolean
   is (Drive.LBA48);

   function Has_DMA (Drive : ATA_Drive) return Boolean
   is (Drive.DMA);

   function Max_Multiple (Drive : ATA_Drive) return Natural
   is (Drive.Max_Multiple);

   function Multiple (Drive : ATA_Drive) return Natural
   is (Drive.Multiple);

   function Drive_Index (Drive : ATA_Drive) return ATA_Drive_Index
   is (Drive.Index);

   function Command_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Command_Cap);

   function Control_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Control_Cap);

   function Data_8_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Data_8_Cap);

   function Data_16_Read_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Data_16_Read_Cap);

   function Data_16_Write_Port
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Data_16_Write_Cap);

   function Get_Status (Drive : ATA_Drive) return ATA_Status
   is (Drive.Status);

   function Block_Size
     (Drive : ATA_Drive)
      return Rose.Devices.Block.Block_Size_Type
   is (Drive.Block_Size);

   function Block_Count
     (Drive : ATA_Drive)
      return Rose.Devices.Block.Block_Address_Type
   is (Drive.Block_Count);

   function Get_Parameters_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Get_Parameters_Cap);

   function Read_Block_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Read_Block_Cap);

   function Write_Block_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Write_Block_Cap);

   function Flush_Cap
     (Drive : ATA_Drive)
      return Rose.Capabilities.Capability
   is (Drive.Flush_Cap);

end ATA.Drives;
