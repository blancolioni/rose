with Rose.Formats.ELF;
with Rose.Words;

package Elf.Headers
  with SPARK_Mode
is

   --  What the loader reads of the file header and the program headers of
   --  an image of either class, in one form: offsets, addresses and sizes
   --  are Word_64 whatever the class (#1763).  Nothing here is checked:
   --  see Elf.Segments for what the loader may trust.

   use type Rose.Formats.ELF.E_Machines;

   type Header_Info is
      record
         Class        : Natural := 0;
         Machine      : Rose.Formats.ELF.E_Machines :=
                          Rose.Formats.ELF.EM_None;
         Entry_Point  : Rose.Words.Word_64 := 0;
         Table_Offset : Rose.Words.Word_64 := 0;
         Table_Count  : Natural := 0;
         Entry_Size   : Natural := 0;
      end record;
   --  The class (ELFCLASS32 or ELFCLASS64), the machine, the entry point,
   --  and where the program headers are: Table_Count of them, each
   --  Entry_Size bytes, from Table_Offset.

   function To_Info
     (Header : Rose.Formats.ELF.Elf32_Header)
      return Header_Info
   is (Class        => Natural (Header.E_Ident (Rose.Formats.ELF.EI_Class)),
       Machine      => Header.E_Machine,
       Entry_Point  => Rose.Words.Word_64 (Header.E_Entry),
       Table_Offset => Rose.Words.Word_64 (Header.E_Phoff),
       Table_Count  => Natural (Header.E_Phnum),
       Entry_Size   => Natural (Header.E_Phentsize));

   function To_Info
     (Header : Rose.Formats.ELF.Elf64_Header)
      return Header_Info
   is (Class        => Natural (Header.E_Ident (Rose.Formats.ELF.EI_Class)),
       Machine      => Header.E_Machine,
       Entry_Point  => Header.E_Entry,
       Table_Offset => Header.E_Phoff,
       Table_Count  => Natural (Header.E_Phnum),
       Entry_Size   => Natural (Header.E_Phentsize));

   function For_This_Machine (Info : Header_Info) return Boolean
   is (Info.Class = Rose.Formats.ELF.This_Class
       and then Info.Machine = Rose.Formats.ELF.This_Machine);
   --  The image is for the machine and the class that Rose is built for.

   type Program_Entry is
      record
         Segment_Type    : Rose.Formats.ELF.Program_Header_Type :=
                             Rose.Formats.ELF.PT_NULL;
         Flags           : Rose.Words.Word_32 := 0;
         File_Offset     : Rose.Words.Word_64 := 0;
         Virtual_Address : Rose.Words.Word_64 := 0;
         File_Size       : Rose.Words.Word_64 := 0;
         Memory_Size     : Rose.Words.Word_64 := 0;
      end record;
   --  A program header of either class.

   function To_Entry
     (Header : Rose.Formats.ELF.Elf32_Program_Header)
      return Program_Entry
   is (Segment_Type    => Header.P_Type,
       Flags           => Header.P_Flags,
       File_Offset     => Rose.Words.Word_64 (Header.P_Offset),
       Virtual_Address => Rose.Words.Word_64 (Header.P_VAddr),
       File_Size       => Rose.Words.Word_64 (Header.P_FileSz),
       Memory_Size     => Rose.Words.Word_64 (Header.P_MemSz));

   function To_Entry
     (Header : Rose.Formats.ELF.Elf64_Program_Header)
      return Program_Entry
   is (Segment_Type    => Header.P_Type,
       Flags           => Header.P_Flags,
       File_Offset     => Header.P_Offset,
       Virtual_Address => Header.P_VAddr,
       File_Size       => Header.P_FileSz,
       Memory_Size     => Header.P_MemSz);

end Elf.Headers;
