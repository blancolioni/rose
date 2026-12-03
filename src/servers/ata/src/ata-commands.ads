with System.Storage_Elements;

with Rose.Words;

with Rose.Devices.Block;

with ATA.Drives;

package ATA.Commands is

   type ATA_Command_Type is new Rose.Words.Word_8;
   ATA_Read_Sectors   : constant ATA_Command_Type := 16#20#;
   ATA_Write_Sectors  : constant ATA_Command_Type := 16#30#;

   ATA_Read_Sectors_Ext  : constant ATA_Command_Type := 16#24#;
   ATA_Write_Sectors_Ext : constant ATA_Command_Type := 16#34#;
   --  The LBA48 forms, for an address of 2 ** 28 or more (#325)

   ATA_Read_Multiple      : constant ATA_Command_Type := 16#C4#;
   ATA_Write_Multiple     : constant ATA_Command_Type := 16#C5#;
   ATA_Set_Multiple_Mode  : constant ATA_Command_Type := 16#C6#;
   ATA_Read_Multiple_Ext  : constant ATA_Command_Type := 16#29#;
   ATA_Write_Multiple_Ext : constant ATA_Command_Type := 16#39#;
   --  A block of sectors for each interrupt, not one sector

   ATA_Read_DMA      : constant ATA_Command_Type := 16#C8#;
   ATA_Write_DMA     : constant ATA_Command_Type := 16#CA#;
   ATA_Read_DMA_Ext  : constant ATA_Command_Type := 16#25#;
   ATA_Write_DMA_Ext : constant ATA_Command_Type := 16#35#;
   --  Bus-master DMA, one interrupt for the command (#1233)

   ATA_Flush_Cache    : constant ATA_Command_Type := 16#E7#;

   ATA_Identify       : constant ATA_Command_Type := 16#EC#;

   ATAPI_Packet       : constant ATA_Command_Type := 16#A0#;
   ATAPI_Identify     : constant ATA_Command_Type := 16#A1#;
   ATAPI_Read         : constant ATA_Command_Type := 16#A8#;

   type ATA_Command is private;

   procedure Initialize_Command
     (Item    : out ATA_Command;
      Command : ATA_Command_Type;
      Master  : Boolean;
      Use_LBA : Boolean := True);

   function Send_Command
     (Drive        : ATA.Drives.ATA_Drive;
      Command      : ATA_Command;
      Log          : Boolean := False)
      return Boolean;

   procedure Log_Command
     (Drive   : ATA.Drives.ATA_Drive;
      Message : String;
      Command : ATA_Command);

   procedure Send_Control
     (Drive : ATA.Drives.ATA_Drive;
      Value : Rose.Words.Word_8);

   function Poll_Status_Bits
     (Drive : ATA.Drives.ATA_Drive;
      Busy  : Boolean := False;
      DRQ   : Boolean := False)
      return Boolean;

   procedure Read_Sectors
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sectors : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);

   procedure Write_Sectors
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sectors : System.Storage_Elements.Storage_Array;
      Success : out Boolean);

   procedure Flush
     (Drive   : ATA.Drives.ATA_Drive;
      Success : out Boolean);
   --  Return when the drive's write cache is on the medium (FLUSH CACHE,
   --  #505).  An ATAPI drive has nothing to flush.

   function Current_Selected_Drive return ATA.Drives.ATA_Drive_Index;

private

   type Command_Register is
     (Data, Error, Sector_Count, Sector_Number,
      Cylinder_Low, Cylinder_High, Select_Drive,
      Command_Status);

   function Precomp return Command_Register renames Error;

   type ATA_Command is
      record
         Command        : ATA_Command_Type;
         Master         : Boolean;
         Use_LBA        : Boolean            := True;
         LBA48          : Boolean            := False;
         Atapi          : Boolean            := False;
         LBA            : Rose.Devices.Block.Block_Address_Type := 0;
         Data           : Rose.Words.Word_8  := 0;
         Error          : Rose.Words.Word_8  := 0;
         Sector_Count   : Rose.Words.Word_8  := 0;
         Sector         : Rose.Words.Word_8  := 0;
         Cylinder       : Rose.Words.Word_16 := 0;
         Max_Byte_Count : Rose.Words.Word_16 := 0;
      end record;

   R_Control       : constant Rose.Words.Word_8 := 0;
   R_Error         : constant Rose.Words.Word_8 := 1;
   R_Features      : constant Rose.Words.Word_8 := 1;
   R_Sector_Count  : constant Rose.Words.Word_8 := 2;
   R_Sector_Number : constant Rose.Words.Word_8 := 3;
   R_Cylinder_Low  : constant Rose.Words.Word_8 := 4;
   R_Cylinder_High : constant Rose.Words.Word_8 := 5;
   R_Select_Drive  : constant Rose.Words.Word_8 := 6;
   R_Command       : constant Rose.Words.Word_8 := 7;
   R_Status        : constant Rose.Words.Word_8 := 7;

end ATA.Commands;
