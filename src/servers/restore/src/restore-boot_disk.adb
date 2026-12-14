with System.Storage_Elements;

with Rose.Console_IO;
with Rose.Directories;

with Rose.Interfaces.Storage.Block_Array.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;

package body Restore.Boot_Disk is

   use System.Storage_Elements;
   use Rose.Interfaces.Storage.Block_Array;
   use Rose.Interfaces.Storage.Block_Array.Client;

   Boot_Directory : constant String := "/rose/install/boot/";

   MBR_Code_Bytes : constant := 440;
   --  The part of block 0 that is boot code.  The rest holds the disk
   --  signature and the protective MBR, which the GPT needs.

   Buffer : Storage_Array (1 .. Storage_Offset (Max_Block_Size))
     with Alignment => 4096;

   procedure Write_File
     (Name   : String;
      Device : Rose.Capabilities.Capability);
   --  Write the file Name in Boot_Directory to Device, from its first
   --  block, if it fits

   procedure Write_MBR;

   -----------------------
   -- Write_Boot_Loader --
   -----------------------

   procedure Write_Boot_Loader is
   begin
      Rose.Console_IO.Put_Line ("restore: writing boot loader");
      Write_MBR;
      Write_File ("core.img", BIOS_Boot_Cap);
      Write_File ("boot.fat", Boot_Partition_Cap);
   end Write_Boot_Loader;

   ----------------
   -- Write_File --
   ----------------

   procedure Write_File
     (Name   : String;
      Device : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Directories.File_Size;
      Path        : constant String := Boot_Directory & Name;
      Client      : Block_Array_Client;
      Block_Count : Block_Address_Type;
      Block_Size  : Block_Size_Type;
   begin
      if Device = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line
           ("restore: no partition for " & Name & "; not written");
         return;
      end if;

      if not Rose.Directories.Exists (Path) then
         Rose.Console_IO.Put_Line ("restore: cannot find " & Path);
         return;
      end if;

      Open (Client, Device);
      Get_Parameters (Client, Block_Count, Block_Size);

      if Block_Size = 0
        or else Rose.Directories.Size (Path)
          > Rose.Directories.File_Size (Block_Count)
            * Rose.Directories.File_Size (Block_Size)
      then
         Rose.Console_IO.Put_Line
           ("restore: " & Name & " does not fit its partition;"
            & " not written");
         return;
      end if;

      declare
         use Rose.Interfaces.Streams.Releasable_Reader.Client;
         Reader  : Releasable_Reader_Client;
         Block   : Storage_Array renames
                     Buffer (1 .. Storage_Offset (Block_Size));
         Filled  : Storage_Count := 0;
         Address : Block_Address_Type := 0;
      begin
         Rose.Directories.Open (Reader, Path);

         loop
            declare
               Part  : Storage_Array (1 .. Block'Last - Filled)
                 with Import, Address => Block (Filled + 1)'Address;
               Count : Storage_Count;
               --  Part starts at 1, so its Last is the number of bytes
               --  read, whether idle gives Last as a count or as an
               --  index of the array passed (idle#93, #1640).
            begin
               Read (Reader, Part, Count);
               exit when Rose.Interfaces.Streams.Releasable_Reader.Client
                 .Has_Error
                 or else Count = 0;
               Filled := Filled + Count;
            end;

            if Filled = Block'Last then
               Write_Blocks (Client, Address, 1, Block);
               Address := Address + 1;
               Filled := 0;
            end if;
         end loop;

         if Filled > 0 then
            Block (Filled + 1 .. Block'Last) := (others => 0);
            Write_Blocks (Client, Address, 1, Block);
            Address := Address + 1;
         end if;

         Release (Reader);

         --  A file that couldn't be read leaves a disk that doesn't
         --  boot, and the install would otherwise carry on as if it
         --  had worked. The boot tests look for the FAIL.

         declare
            Expected : constant Rose.Directories.File_Size :=
                         (Rose.Directories.Size (Path)
                          + Rose.Directories.File_Size (Block_Size) - 1)
                         / Rose.Directories.File_Size (Block_Size);
         begin
            if Rose.Directories.File_Size (Address) < Expected then
               Rose.Console_IO.Put ("restore: FAIL: wrote " & Name & ": ");
               Rose.Console_IO.Put (Integer (Address));
               Rose.Console_IO.Put (" of ");
               Rose.Console_IO.Put (Integer (Expected));
               Rose.Console_IO.Put_Line
                 (" blocks; the disk will not boot");
            else
               Rose.Console_IO.Put ("restore: wrote " & Name & ": ");
               Rose.Console_IO.Put (Integer (Address));
               Rose.Console_IO.Put_Line (" blocks");
            end if;
         end;
      end;
   end Write_File;

   ---------------
   -- Write_MBR --
   ---------------

   procedure Write_MBR is
      use type Rose.Capabilities.Capability;
      Path   : constant String := Boot_Directory & "boot.img";
      Client : Block_Array_Client;
      Block  : Storage_Array renames Buffer (1 .. 512);
   begin
      if MBR_Cap = Rose.Capabilities.Null_Capability
        or else not Rose.Directories.Exists (Path)
      then
         Rose.Console_IO.Put_Line ("restore: cannot write the MBR");
         return;
      end if;

      Open (Client, MBR_Cap);
      Read_Blocks (Client, 0, 1, Block);

      declare
         use Rose.Interfaces.Streams.Releasable_Reader.Client;
         Reader : Releasable_Reader_Client;
         Code   : Storage_Array (1 .. 512);
         Last   : Storage_Count := 0;
      begin
         Rose.Directories.Open (Reader, Path);
         while Last < Code'Last loop
            declare
               Part  : Storage_Array (1 .. Code'Last - Last)
                 with Import, Address => Code (Last + 1)'Address;
               Count : Storage_Count;
               --  Part starts at 1, so its Last is the number of bytes
               --  read (idle#93, #1640).
            begin
               Read (Reader, Part, Count);
               exit when Rose.Interfaces.Streams.Releasable_Reader.Client
                 .Has_Error
                 or else Count = 0;
               Last := Last + Count;
            end;
         end loop;
         Release (Reader);

         if Last < MBR_Code_Bytes then
            Rose.Console_IO.Put_Line ("restore: boot.img is too short");
            return;
         end if;

         Block (1 .. MBR_Code_Bytes) := Code (1 .. MBR_Code_Bytes);
      end;

      Write_Blocks (Client, 0, 1, Block);
      Rose.Console_IO.Put_Line ("restore: wrote the MBR");
   end Write_MBR;

end Restore.Boot_Disk;
