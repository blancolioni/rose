with Rose.Devices.Port_IO;
with Rose.Interfaces.Storage.Block_Array;
with Rose.Console_IO;

with ATA.DMA;

package body ATA.Commands is

   Max_Multiple_Sectors : constant := 16;
   --  The most sectors for each interrupt, with READ and WRITE MULTIPLE
   --  where the drive has them.  1 turns multiple mode off: a sector
   --  for each interrupt, as without them.

   Max_Command_Sectors : constant := 128;
   --  The most sectors in one command: LBA28's sector count register
   --  takes up to 255, and 128 is a whole number of blocks.

   procedure Set_Multiple_Mode (Drive : ATA.Drives.ATA_Drive);
   --  Once for each drive, on its first read or write, since the
   --  drive's interrupts reach the server only once it is serving:
   --  set the drive's block size for READ and WRITE MULTIPLE.

   Max_Status_Wait  : constant := 400;
   Warn_Status_Wait : constant := 100;

   Selected_Drive      : ATA.Drives.ATA_Drive_Index := 0;
   Have_Selected_Drive : Boolean := False;

   function Check_Drive_OK
     (Drive : ATA.Drives.ATA_Drive)
      return Boolean;

   function To_Select_Drive
     (Master  : Boolean;
      LBA     : Boolean;
      Address : Rose.Devices.Block.Block_Address_Type := 0)
      return Rose.Words.Word_8;

   function Select_Drive
     (Drive : ATA.Drives.ATA_Drive)
      return Boolean;

   procedure Sector_Command
     (Drive   : ATA.Drives.ATA_Drive;
      Write   : Boolean;
      LBA     : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Command : out ATA_Command);

   procedure Read_Sectors_ATAPI
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sector  : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);

   procedure DMA_Transfer
     (Drive   : ATA.Drives.ATA_Drive;
      Write   : Boolean;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Buffer  : System.Address;
      Success : out Boolean);
   --  Read or write Count sectors at Buffer with bus-master DMA, in
   --  commands of up to ATA.DMA.Max_Bytes (#1233).

   --------------------
   -- Check_Drive_OK --
   --------------------

   function Check_Drive_OK
     (Drive : ATA.Drives.ATA_Drive)
      return Boolean
   is
      use ATA.Drives;
      Status : constant ATA_Status :=
                 ATA_Status
                   (Rose.Devices.Port_IO.Port_In_8
                      (Data_8_Port (Drive), 7));
   begin
      if (Status and Status_Error) /= 0 then
         Log (Drive, "check_drive_ok: error status");
         return False;
      end if;
      return True;
   end Check_Drive_OK;

   ----------------------------
   -- Current_Selected_Drive --
   ----------------------------

   function Current_Selected_Drive return ATA.Drives.ATA_Drive_Index is
   begin
      return Selected_Drive;
   end Current_Selected_Drive;

   ------------------
   -- DMA_Transfer --
   ------------------

   procedure DMA_Transfer
     (Drive   : ATA.Drives.ATA_Drive;
      Write   : Boolean;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Buffer  : System.Address;
      Success : out Boolean)
   is
      use System.Storage_Elements;
      use Rose.Interfaces.Storage.Block_Array;
      Max_Sectors : constant := ATA.DMA.Max_Bytes / 512;
      Done        : Natural := 0;
      Command     : ATA_Command;
   begin
      Success := False;

      while Done < Count loop
         declare
            N     : constant Positive :=
                      Positive'Min (Count - Done, Max_Sectors);
            Bytes : constant Storage_Count := Storage_Count (N) * 512;
            Here  : constant System.Address :=
                      Buffer + Storage_Offset (Done) * 512;
         begin
            if Write then
               ATA.DMA.Copy_To_Buffer (Here, Bytes);
            end if;

            Sector_Command
              (Drive, Write, Address + Block_Address_Type (Done), N,
               Command);
            Command.Command :=
              (if Write
               then (if Command.LBA48
                     then ATA_Write_DMA_Ext else ATA_Write_DMA)
               else (if Command.LBA48
                     then ATA_Read_DMA_Ext else ATA_Read_DMA));

            ATA.DMA.Prepare (Write, Bytes);

            if not Send_Command (Drive, Command) then
               ATA.Drives.Log (Drive, "dma: sending command failed");
               return;
            end if;

            ATA.DMA.Start;

            if not ATA.Drives.Wait_For_Interrupt (Drive) then
               ATA.DMA.Stop;
               ATA.Drives.Log (Drive, "dma: drive reported an error");
               return;
            end if;

            if not ATA.DMA.Finish then
               ATA.Drives.Log (Drive, "dma: controller reported an error");
               return;
            end if;

            if not Write then
               ATA.DMA.Copy_From_Buffer (Here, Bytes);
            end if;

            Done := Done + N;
         end;
      end loop;

      Success := True;
   end DMA_Transfer;

   -----------
   -- Flush --
   -----------

   procedure Flush
     (Drive   : ATA.Drives.ATA_Drive;
      Success : out Boolean)
   is
      Command : ATA_Command;
   begin
      Success := False;

      if ATA.Drives.Is_Dead (Drive) then
         ATA.Drives.Log (Drive, "drive is dead");
         return;
      end if;

      if ATA.Drives.Is_Atapi (Drive) then
         Success := True;
         return;
      end if;

      --  FLUSH CACHE has no data.  The drive interrupts when the cache is
      --  on the medium, or when it fails.

      Initialize_Command
        (Command, ATA_Flush_Cache, ATA.Drives.Is_Master (Drive));

      if not Send_Command (Drive, Command) then
         ATA.Drives.Log (Drive, "sending flush command failed");
         return;
      end if;

      if not ATA.Drives.Wait_For_Interrupt (Drive) then
         ATA.Drives.Log (Drive, "flush: no interrupt");
         return;
      end if;

      if not Poll_Status_Bits (Drive, Busy => False) then
         ATA.Drives.Log (Drive, "flush: drive still busy");
         return;
      end if;

      if not Check_Drive_OK (Drive) then
         ATA.Drives.Log (Drive, "error detected after flush");
         return;
      end if;

      Success := True;
   end Flush;

   ------------------------
   -- Initialize_Command --
   ------------------------

   procedure Initialize_Command
     (Item    : out ATA_Command;
      Command : ATA_Command_Type;
      Master  : Boolean;
      Use_LBA : Boolean := True)
   is
   begin
      Item := (Command => Command, Master => Master, Use_LBA => Use_LBA,
               others  => <>);
   end Initialize_Command;

   -----------------
   -- Log_Command --
   -----------------

   procedure Log_Command
     (Drive   : ATA.Drives.ATA_Drive;
      Message : String;
      Command : ATA_Command)
   is
      use Rose.Console_IO;
   begin
      Put ("ata: ");
      Put ("hd");
      Put (Character'Val (48 + Natural (ATA.Drives.Drive_Index (Drive))));
      Put (": ");
      Put (Message);
      Put (": ");
      Put (Rose.Words.Word_8 (Command.Command));
      Put (" ");
      Put (if Command.Master then " master" else " slave");
      Put (if Command.Use_LBA then " lba" else " chs");
      Put (if Command.Atapi then " atapi" else " ata");
      Put (" ");
      Put (Natural (Command.LBA));
      New_Line;
   end Log_Command;

   ----------------------
   -- Poll_Status_Bits --
   ----------------------

   function Poll_Status_Bits
     (Drive : ATA.Drives.ATA_Drive;
      Busy  : Boolean := False;
      DRQ   : Boolean := False)
      return Boolean
   is
      Status : ATA.Drives.ATA_Status;
   begin

      for I in 1 .. 4 loop
         Status :=
           ATA.Drives.ATA_Status
             (Rose.Devices.Port_IO.Port_In_8
                (ATA.Drives.Data_8_Port (Drive), 7));
      end loop;

      for I in 1 .. Max_Status_Wait loop

         Status :=
           ATA.Drives.ATA_Status
             (Rose.Devices.Port_IO.Port_In_8
                (ATA.Drives.Data_8_Port (Drive), 7));

         declare
            use ATA.Drives;
            Busy_Bit : constant Boolean :=
                         (Status and Status_Busy) /= 0;
            DRQ_Bit  : constant Boolean :=
                         (Status and Status_DRQ) /= 0;
            Err_Bit  : constant Boolean :=
                         (Status and Status_Error) /= 0;
         begin
            if Err_Bit then
               return False;
            elsif Busy_Bit = Busy and then
              (not DRQ or else DRQ_Bit)
            then
               if I > Warn_Status_Wait then
                  Log (Drive, "excessive polls in Poll_Status_Bits");
               end if;
               return True;
            end if;
         end;

      end loop;

      declare
         use ATA.Drives;
         procedure Put (Mask  : ATA_Status;
                        Text  : String);
         ---------
         -- Put --
         ---------

         procedure Put (Mask  : ATA_Status;
                        Text  : String)
         is
         begin
            if (Status and Mask) = Mask then
               Rose.Console_IO.Put (" ");
               Rose.Console_IO.Put (Text);
            end if;
         end Put;

      begin
         Rose.Console_IO.Put ("ata: hd");
         Rose.Console_IO.Put
           (Character'Val (48 + ATA.Drives.Drive_Index (Drive)));
         Rose.Console_IO.Put (": poll-status-bits failed; last status");
         Put (Status_Error, "ERR");
         Put (Status_DRQ, "DRQ");
         Put (Status_Busy, "BSY");
      end;

      Rose.Console_IO.Put ("; expected ");
      Rose.Console_IO.Put (if Busy then "" else " not");
      Rose.Console_IO.Put (" BSY,");
      Rose.Console_IO.Put (if DRQ then "" else " not");
      Rose.Console_IO.Put (" DRQ");
      Rose.Console_IO.New_Line;
      return False;

   end Poll_Status_Bits;

   -----------------
   -- Read_Sector --
   -----------------

   procedure Read_Sectors
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sectors : out System.Storage_Elements.Storage_Array;
      Success : out Boolean)
   is
      use System.Storage_Elements;
      Index : Storage_Offset := Sectors'First - 1;
      Command : ATA_Command;
      Data_Port : constant Rose.Capabilities.Capability :=
                    ATA.Drives.Data_16_Read_Port (Drive);
   begin

      Success := False;

      if ATA.Drives.Is_Dead (Drive) then
         ATA.Drives.Log (Drive, "drive is dead");
      end if;

      if not Select_Drive (Drive) then
         ATA.Drives.Log (Drive, "Read_Sectors: select drive failed");
      end if;

      if ATA.Drives.Is_Atapi (Drive) then
         Read_Sectors_ATAPI (Drive, Address, Count, Sectors, Success);
         return;
      end if;

      if Sectors'Length < Storage_Count (Count) * 512 then
         ATA.Drives.Log (Drive, "read: buffer too short");
         return;
      end if;

      if ATA.DMA.Available and then ATA.Drives.Has_DMA (Drive) then
         DMA_Transfer
           (Drive, False, Address, Count, Sectors'Address, Success);
         return;
      end if;

      Set_Multiple_Mode (Drive);

      --  A command for up to Max_Command_Sectors, and an interrupt for
      --  each block of Multiple sectors in it.

      declare
         use Rose.Interfaces.Storage.Block_Array;
         Done : Natural := 0;
      begin
         while Done < Count loop
            declare
               N     : constant Positive :=
                         Positive'Min (Count - Done, Max_Command_Sectors);
               Next  : constant Block_Address_Type :=
                         Address + Block_Address_Type (Done);
               Left  : Natural := N;
            begin
               Sector_Command (Drive, False, Next, N, Command);

               if not Send_Command (Drive, Command) then
                  ATA.Drives.Log (Drive, "sending read command failed");
                  return;
               end if;

               while Left > 0 loop
                  declare
                     Block : constant Positive :=
                               Positive'Min
                                 (Left,
                                  Natural'Max
                                    (1, ATA.Drives.Multiple (Drive)));
                  begin
                     if not ATA.Drives.Wait_For_Interrupt (Drive) then
                        ATA.Drives.Log
                          (Drive, "read: ready interrupt failed to arrive");
                        ATA.Drives.Set_Dead (Drive);
                        return;
                     end if;

                     if not Poll_Status_Bits
                       (Drive,
                        Busy => False,
                        DRQ  => True)
                     then
                        ATA.Drives.Log (Drive, "read: waiting for DRQ failed");
                        ATA.Drives.Set_Dead (Drive);
                        return;
                     end if;

                     --  A word from the port is its low byte first,
                     --  which is the order of the bytes in memory.

                     Rose.Devices.Port_IO.Port_In_16_Block
                       (Port   => Data_Port,
                        Buffer => Sectors (Index + 1)'Address,
                        Bytes  => Storage_Count (Block) * 512);
                     Index := Index + Storage_Offset (Block) * 512;

                     Left := Left - Block;
                  end;
               end loop;

               if not Check_Drive_OK (Drive) then
                  ATA.Drives.Log (Drive, "error detected after read");
                  return;
               end if;

               Done := Done + N;
            end;
         end loop;
      end;

      Success := True;

   end Read_Sectors;

   -----------------------
   -- Read_Sector_ATAPI --
   -----------------------

   procedure Read_Sectors_ATAPI
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sector  : out System.Storage_Elements.Storage_Array;
      Success : out Boolean)
   is
      pragma Unreferenced (Count);
      use Rose.Interfaces.Storage.Block_Array;
      use Rose.Words;
      use ATA.Drives;
      use System.Storage_Elements;
      Atapi_Command : array (1 .. 6) of Word_16 :=
                        (1 => Word_16 (ATAPI_Read), others => 0);
      Data          : Rose.Devices.Port_IO.Word_8_Data_Array (1 .. 6);
      Command_Port  : constant Rose.Capabilities.Capability :=
                        ATA.Drives.Command_Port (Drive);
      Status_Port   : constant Rose.Capabilities.Capability :=
                        ATA.Drives.Data_8_Port (Drive);
      Block_Size    : constant Word_16 :=
                        Word_16 (ATA.Drives.Block_Size (Drive));
      Data_Out      : constant Rose.Capabilities.Capability :=
                        Data_16_Write_Port (Drive);
      Data_In      : constant Rose.Capabilities.Capability :=
                        Data_16_Read_Port (Drive);
   begin

      Success := False;

      Data (1) := (1, 0);
      Data (2) := (4, Word_8 (Block_Size mod 256));
      Data (3) := (5, Word_8 (Block_Size / 256));
      Data (4) := (7, Word_8 (ATAPI_Packet));

      Rose.Devices.Port_IO.Port_Out_8
        (Port => Command_Port,
         Data => Data (1 .. 4));

      if not Poll_Status_Bits (Drive) then
         ATA.Drives.Log (Drive, "unresponsive after sending ATA command");
         ATA.Drives.Set_Dead (Drive);
         return;
      end if;

      Atapi_Command (5) := 1 * 256;  --  1 sector
      --  READ (10) takes the address big-endian in bytes 2 .. 5, which
      --  are words 2 and 3, each little-endian. Each byte is reduced
      --  mod 256: past sector 65535, Address / 256 would otherwise
      --  carry into the low byte, and the drive read the wrong sector
      --  (#1225).

      Atapi_Command (2) := Word_16 ((Address / 2 ** 24) mod 256)
        + Word_16 ((Address / 2 ** 16) mod 256) * 2 ** 8;
      Atapi_Command (3) :=
        Word_16 ((Address / 256) mod 256)
        + 256 * Word_16 (Address mod 256);

      for W of Atapi_Command loop
         Rose.Devices.Port_IO.Port_Out_16
           (Port  => Data_Out,
            Value => W);
      end loop;

      if not Wait_For_Interrupt (Drive) then
         ATA.Drives.Log (Drive, "no IRQ after sending ATAPI packet");
         ATA.Drives.Set_Dead (Drive);
         return;
      end if;

      declare
         Size_Lo : constant Word_8 :=
                     Rose.Devices.Port_IO.Port_In_8
                       (Status_Port, 4);
         Size_Hi : constant Word_8 :=
                     Rose.Devices.Port_IO.Port_In_8
                       (Status_Port, 5);
         Available_Size : constant Word_16 :=
                            Word_16 (Size_Lo)
                            + 256 * Word_16 (Size_Hi);
      begin
         if Available_Size /= Block_Size then
            Rose.Console_IO.Put ("ata: expected ");
            Rose.Console_IO.Put (Natural (Block_Size));
            Rose.Console_IO.Put (" bytes, but drive reported ");
            Rose.Console_IO.Put (Natural (Available_Size));
            Rose.Console_IO.New_Line;
            return;
         end if;
      end;

      if Storage_Count (Block_Size) > Sector'Length then
         ATA.Drives.Log (Drive, "ATAPI block is too big for the buffer");
         return;
      end if;

      Rose.Devices.Port_IO.Port_In_16_Block
        (Port   => Data_In,
         Buffer => Sector (Sector'First)'Address,
         Bytes  => Storage_Count (Block_Size));

      if not Wait_For_Interrupt (Drive) then
         ATA.Drives.Log (Drive, "no IRQ after reading ATAPI data");
         ATA.Drives.Set_Dead (Drive);
         return;
      end if;

      if not Poll_Status_Bits (Drive) then
         return;
      end if;

      Success := True;

   end Read_Sectors_ATAPI;

   --------------------
   -- Sector_Command --
   --------------------

   procedure Sector_Command
     (Drive   : ATA.Drives.ATA_Drive;
      Write   : Boolean;
      LBA     : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Command : out ATA_Command)
   is
      use type Rose.Devices.Block.Block_Address_Type;

      --  LBA28 addresses the first 2 ** 28 blocks.  A drive with LBA48
      --  is given the rest with the commands' EXT forms (#325).

      Ext   : constant Boolean :=
                ATA.Drives.Is_LBA48 (Drive)
                and then LBA + Rose.Devices.Block.Block_Address_Type (Count)
                  - 1 >= 2 ** 28;
      Multi : constant Boolean := ATA.Drives.Multiple (Drive) > 1;
   begin
      if ATA.Drives.Is_Atapi (Drive) then
         Command := (Command        => ATAPI_Packet,
                     Master         => ATA.Drives.Is_Master (Drive),
                     Atapi          => True,
                     Max_Byte_Count => 2048,
                     LBA            => LBA,
                     Sector_Count   => 1,
                     others         => <>);
      else
         Command := (Command      =>
                       (if Write
                        then (if Ext
                              then (if Multi
                                    then ATA_Write_Multiple_Ext
                                    else ATA_Write_Sectors_Ext)
                              elsif Multi
                              then ATA_Write_Multiple
                              else ATA_Write_Sectors)
                        else (if Ext
                              then (if Multi
                                    then ATA_Read_Multiple_Ext
                                    else ATA_Read_Sectors_Ext)
                              elsif Multi
                              then ATA_Read_Multiple
                              else ATA_Read_Sectors)),
                     Master       => ATA.Drives.Is_Master (Drive),
                     Use_LBA      => True,
                     LBA48        => Ext,
                     Sector_Count => Rose.Words.Word_8 (Count),
                     LBA          => LBA,
                     others       => <>);
      end if;
   end Sector_Command;

   ------------------
   -- Select_Drive --
   ------------------

   function Select_Drive
     (Drive : ATA.Drives.ATA_Drive)
      return Boolean
   is
      use type ATA.Drives.ATA_Drive_Index;
   begin

      if Have_Selected_Drive
        and then Selected_Drive = ATA.Drives.Drive_Index (Drive)
      then
         return True;
      end if;

      if not Poll_Status_Bits (Drive) then
         ATA.Drives.Log
           (Drive, "select-drive: pre poll status bits failed");
         return False;
      end if;

      Rose.Devices.Port_IO.Port_Out_8
        (ATA.Drives.Command_Port (Drive), R_Select_Drive,
         To_Select_Drive
           (Master  => ATA.Drives.Is_Master (Drive),
            LBA     => True,
            Address => 0));

      if not Poll_Status_Bits (Drive) then
         ATA.Drives.Log
           (Drive, "select-drive: post poll status bits failed");
         return False;
      end if;

      --  Send_Command writes the register again with each command,
      --  with the command's address.  The drive is the same, so that
      --  needs no wait.

      Selected_Drive := ATA.Drives.Drive_Index (Drive);
      Have_Selected_Drive := True;

      if False then
         ATA.Drives.Log (ATA.Drives.Get (Selected_Drive), "selected");
      end if;

      return True;

   end Select_Drive;

   ------------------
   -- Send_Command --
   ------------------

   function Send_Command
     (Drive        : ATA.Drives.ATA_Drive;
      Command      : ATA_Command;
      Log          : Boolean := False)
      return Boolean
   is
      Command_Port : constant Rose.Capabilities.Capability :=
                       ATA.Drives.Command_Port (Drive);
   begin

      if not Select_Drive (Drive) then
         return False;
      end if;

      declare
         use Rose.Words;
         use type Rose.Devices.Block.Block_Address_Type;

         --  The address in two halves, since the run time has no 64-bit
         --  division.

         LBA  : constant Rose.Devices.Block.Block_Address_Type :=
                  Command.LBA;
         Low  : constant Word_32 := Word_32 (LBA mod 2 ** 32);
         High : constant Word_32 := Word_32 (LBA / 2 ** 32);
         Data : Rose.Devices.Port_IO.Word_8_Data_Array (1 .. 12);
         Last : Positive;

      begin

         --  The drive/head register is written with every command.  For
         --  LBA28 its low four bits are bits 24 to 27 of the address
         --  (#325); for LBA48 and CHS they are zero.

         Data (1) :=
           (R_Select_Drive,
            To_Select_Drive
              (Master  => ATA.Drives.Is_Master (Drive),
               LBA     => True,
               Address =>
                 (if Command.Use_LBA and then not Command.LBA48
                  then LBA else 0)));

         if Command.LBA48 then

            --  Each register takes two bytes, the high one first.

            Data (2) := (R_Features, 0);
            Data (3) := (R_Features, 0);
            Data (4) := (R_Sector_Count, 0);
            Data (5) := (R_Sector_Number, Word_8 (Low / 2 ** 24));
            Data (6) := (R_Cylinder_Low, Word_8 (High mod 256));
            Data (7) := (R_Cylinder_High, Word_8 (High / 2 ** 8 mod 256));
            Data (8) := (R_Sector_Count, Command.Sector_Count);
            Data (9) := (R_Sector_Number, Word_8 (Low mod 256));
            Data (10) := (R_Cylinder_Low, Word_8 (Low / 2 ** 8 mod 256));
            Data (11) :=
              (R_Cylinder_High, Word_8 (Low / 2 ** 16 mod 256));
            Last := 12;

         else

            Data (2) := (R_Features, 0);
            Data (3) := (R_Sector_Count, Command.Sector_Count);

            if Command.Use_LBA then
               Data (4) := (R_Sector_Number, Word_8 (Low mod 256));
               Data (5) := (R_Cylinder_Low, Word_8 (Low / 2 ** 8 mod 256));
               Data (6) :=
                 (R_Cylinder_High, Word_8 (Low / 2 ** 16 mod 256));
            else
               Data (4) := (R_Sector_Number, Command.Sector);
               Data (5) :=
                 (R_Cylinder_Low, Word_8 (Command.Cylinder mod 256));
               Data (6) :=
                 (R_Cylinder_High, Word_8 (Command.Cylinder / 256));
            end if;
            Last := 7;

         end if;

         Data (Last) := (R_Command, Rose.Words.Word_8 (Command.Command));

         if False and then Log then
            Rose.Console_IO.Put ("command:");
            for Item of Data (1 .. Last) loop
               Rose.Console_IO.Put (" ");
               Rose.Console_IO.Put (Item.Data);
            end loop;
            Rose.Console_IO.New_Line;
         end if;

         Rose.Devices.Port_IO.Port_Out_8
           (Port => Command_Port,
            Data => Data (1 .. Last));
      end;

      return True;
   end Send_Command;

   ------------------
   -- Send_Control --
   ------------------

   procedure Send_Control
     (Drive : ATA.Drives.ATA_Drive;
      Value : Rose.Words.Word_8)
   is
      Command_Port : constant Rose.Capabilities.Capability :=
                       ATA.Drives.Command_Port (Drive);
   begin
      Rose.Devices.Port_IO.Port_Out_8
        (Command_Port, R_Control, Value);
   end Send_Control;

   -----------------------
   -- Set_Multiple_Mode --
   -----------------------

   procedure Set_Multiple_Mode (Drive : ATA.Drives.ATA_Drive) is
      Count   : Natural := 1;
      Command : ATA_Command;
   begin
      if ATA.Drives.Multiple (Drive) > 0 then
         return;
      end if;

      ATA.Drives.Set_Multiple (Drive, 1);

      --  The block size must be a power of two.

      while Count * 2 <= ATA.Drives.Max_Multiple (Drive)
        and then Count * 2 <= Max_Multiple_Sectors
      loop
         Count := Count * 2;
      end loop;

      if Count < 2 then
         return;
      end if;

      Initialize_Command
        (Command, ATA_Set_Multiple_Mode, ATA.Drives.Is_Master (Drive));
      Command.Sector_Count := Rose.Words.Word_8 (Count);

      if not Send_Command (Drive, Command) then
         ATA.Drives.Log (Drive, "set multiple mode: sending failed");
         return;
      end if;

      if not ATA.Drives.Wait_For_Interrupt (Drive)
        or else not Poll_Status_Bits (Drive, Busy => False)
        or else not Check_Drive_OK (Drive)
      then
         ATA.Drives.Log (Drive, "set multiple mode: refused");
         return;
      end if;

      ATA.Drives.Set_Multiple (Drive, Count);
   end Set_Multiple_Mode;

   ---------------------
   -- To_Select_Drive --
   ---------------------

   function To_Select_Drive
     (Master  : Boolean;
      LBA     : Boolean;
      Address : Rose.Devices.Block.Block_Address_Type := 0)
      return Rose.Words.Word_8
   is
      use Rose.Words;
   begin
      return Boolean'Pos (LBA) * 2 ** 6
        + Boolean'Pos (not Master) * 2 ** 4
        + 2 ** 7 + 2 ** 5
        + Word_8 (Word_32 (Address) / 2 ** 24 mod 16);
   end To_Select_Drive;

   ---------------------
   -- Wait_For_Status --
   ---------------------

--     function Wait_For_Status
--       (Drive     : ATA.Drives.ATA_Drive;
--        Mask      : ATA.Drives.ATA_Status;
--        Value     : ATA.Drives.ATA_Status)
--        return Boolean
--     is
--        use type ATA.Drives.ATA_Status;
--        X : ATA.Drives.ATA_Status := 0;
--        Data_Port : constant Rose.Capabilities.Capability :=
--                      ATA.Drives.Data_8_Port (Drive);
--     begin
--        for I in 1 .. 400 loop
--           if I mod 100 = 0 then
--              Rose.Console_IO.Put_Line ("waiting ...");
--           end if;
--           X := ATA.Drives.ATA_Status
--             (Rose.Devices.Port_IO.Port_In_8 (Data_Port, 7));
--           if (X and Mask) = Value then
--              return True;
--           end if;
--           if (X and 1) /= 0 then
--              return False;
--           end if;
--        end loop;
--        if True then
--           Rose.Console_IO.Put ("wait for status: giving up; last status ");
--           Rose.Console_IO.Put (Rose.Words.Word_8 (X));
--           Rose.Console_IO.Put ("; expected ");
--           Rose.Console_IO.Put (Rose.Words.Word_8 (Mask));
--           Rose.Console_IO.Put (" ");
--           Rose.Console_IO.Put (Rose.Words.Word_8 (Value));
--           Rose.Console_IO.New_Line;
--        end if;
--        return False;
--     end Wait_For_Status;

   ------------------
   -- Write_Sector --
   ------------------

   procedure Write_Sectors
     (Drive   : ATA.Drives.ATA_Drive;
      Address : Rose.Devices.Block.Block_Address_Type;
      Count   : Positive;
      Sectors : System.Storage_Elements.Storage_Array;
      Success : out Boolean)
   is
      use System.Storage_Elements;
      Index   : Storage_Offset := Sectors'First;
      Data_Port : constant Rose.Capabilities.Capability :=
                    ATA.Drives.Data_16_Write_Port (Drive);
      Command : ATA_Command;
   begin

      Success := False;

      if ATA.Drives.Is_Dead (Drive) then
         ATA.Drives.Log (Drive, "drive is dead");
         return;
      end if;

      if Sectors'Length < Storage_Count (Count) * 512 then
         ATA.Drives.Log (Drive, "write: buffer too short");
         return;
      end if;

      if ATA.DMA.Available and then ATA.Drives.Has_DMA (Drive) then
         DMA_Transfer
           (Drive, True, Address, Count, Sectors'Address, Success);
         return;
      end if;

      Set_Multiple_Mode (Drive);

      declare
         use Rose.Interfaces.Storage.Block_Array;
         Done : Natural := 0;
      begin
         while Done < Count loop
            declare
               N     : constant Positive :=
                         Positive'Min (Count - Done, Max_Command_Sectors);
               Next  : constant Block_Address_Type :=
                         Address + Block_Address_Type (Done);
               Left  : Natural := N;
            begin
               Sector_Command (Drive, True, Next, N, Command);

               if not Send_Command (Drive, Command) then
                  ATA.Drives.Log (Drive, "sending write command failed");
                  return;
               end if;

               --  The drive asks for each block with DRQ, and interrupts
               --  when it has taken it.

               while Left > 0 loop
                  declare
                     Block : constant Positive :=
                               Positive'Min
                                 (Left,
                                  Natural'Max
                                    (1, ATA.Drives.Multiple (Drive)));
                  begin
                     if not Poll_Status_Bits (Drive, DRQ => True) then
                        ATA.Drives.Log (Drive, "unresponsive after write");
                        ATA.Drives.Set_Dead (Drive);
                        return;
                     end if;

                     Rose.Devices.Port_IO.Port_Out_16_Block
                       (Port   => Data_Port,
                        Buffer => Sectors (Index)'Address,
                        Bytes  => Storage_Count (Block) * 512);
                     Index := Index + Storage_Offset (Block) * 512;

                     if not ATA.Drives.Wait_For_Interrupt (Drive) then
                        ATA.Drives.Log
                          (Drive, "did not get interupt after write");
                        return;
                     end if;

                     Left := Left - Block;
                  end;
               end loop;

               if not Check_Drive_OK (Drive) then
                  ATA.Drives.Log (Drive, "error detected after write");
                  return;
               end if;

               Done := Done + N;
            end;
         end loop;
      end;
      Success := True;

   end Write_Sectors;

end ATA.Commands;
