with System.Storage_Elements;

with Rose.Words;

package Rose.Formats.ELF is

   pragma Pure;

   --  The parts of the ELF format that Rose's loaders read: the kernel
   --  loads the boot modules (Rose.Formats.ELF.Images), and the elf server
   --  loads every other program (Elf.Loader).  ELF32 and ELF64 files start
   --  with the same identification, type, machine and version, and lay out
   --  the rest of the file header and the program headers differently, so
   --  each class has its own records (#1763).

   subtype Elf32_Address is Rose.Words.Word_32;
   subtype Elf64_Address is Rose.Words.Word_64;

   type E_Identifier is
     new System.Storage_Elements.Storage_Array (0 .. 15);
   for E_Identifier'Size use 128;

   Magic : constant E_Identifier :=
             (16#7F#, 16#45#, 16#4C#, 16#46#, others => 0);

   EI_Class   : constant := 4;
   EI_Data    : constant := 5;
   EI_Version : constant := 6;
   --  Positions in E_Ident.

   ELFCLASS32  : constant := 1;
   ELFCLASS64  : constant := 2;
   ELFDATA2LSB : constant := 1;
   EV_Current  : constant := 1;

   type E_Types is new Rose.Words.Word_16;
   ET_None   : constant E_Types := 0;
   ET_Rel    : constant E_Types := 1;
   ET_Exec   : constant E_Types := 2;
   ET_Dyn    : constant E_Types := 3;
   ET_Core   : constant E_Types := 4;
   ET_Loproc : constant E_Types := 16#FF00#;
   ET_Hiproc : constant E_Types := 16#FFFF#;

   type E_Machines is new Rose.Words.Word_16;
   EM_None   : constant E_Machines := 0;
   EM_M32    : constant E_Machines := 1;
   EM_SPARC  : constant E_Machines := 2;
   EM_386    : constant E_Machines := 3;
   EM_68K    : constant E_Machines := 4;
   EM_88K    : constant E_Machines := 5;
   EM_860    : constant E_Machines := 6;
   EM_MIPS   : constant E_Machines := 7;
   EM_X86_64 : constant E_Machines := 62;

   This_Machine : constant E_Machines :=
                    (if Standard'Address_Size = 64
                     then EM_X86_64 else EM_386);
   This_Class   : constant :=
                    (if Standard'Address_Size = 64
                     then ELFCLASS64 else ELFCLASS32);
   --  The machine and the class of the programs that this build of Rose
   --  runs.  Rose.Checkpoints numbers architectures the same way.

   type Elf32_Header is
      record
         E_Ident     : E_Identifier;
         E_Type      : E_Types;
         E_Machine   : E_Machines;
         E_Version   : Rose.Words.Word_32;
         E_Entry     : Elf32_Address;
         E_Phoff     : Rose.Words.Word_32;
         E_Shoff     : Rose.Words.Word_32;
         E_Flags     : Rose.Words.Word_32;
         E_Ehsize    : Rose.Words.Word_16;
         E_Phentsize : Rose.Words.Word_16;
         E_Phnum     : Rose.Words.Word_16;
         E_Shentsize : Rose.Words.Word_16;
         E_Shnum     : Rose.Words.Word_16;
         E_Shstrndx  : Rose.Words.Word_16;
      end record;

   for Elf32_Header use
      record
         E_Ident     at 0 range 0 .. 127;
         E_Type      at 16 range 0 .. 15;
         E_Machine   at 18 range 0 .. 15;
         E_Version   at 20 range 0 .. 31;
         E_Entry     at 24 range 0 .. 31;
         E_Phoff     at 28 range 0 .. 31;
         E_Shoff     at 32 range 0 .. 31;
         E_Flags     at 36 range 0 .. 31;
         E_Ehsize    at 40 range 0 .. 15;
         E_Phentsize at 42 range 0 .. 15;
         E_Phnum     at 44 range 0 .. 15;
         E_Shentsize at 46 range 0 .. 15;
         E_Shnum     at 48 range 0 .. 15;
         E_Shstrndx  at 50 range 0 .. 15;
      end record;

   for Elf32_Header'Size use 52 * 8;

   type Elf64_Header is
      record
         E_Ident     : E_Identifier;
         E_Type      : E_Types;
         E_Machine   : E_Machines;
         E_Version   : Rose.Words.Word_32;
         E_Entry     : Elf64_Address;
         E_Phoff     : Rose.Words.Word_64;
         E_Shoff     : Rose.Words.Word_64;
         E_Flags     : Rose.Words.Word_32;
         E_Ehsize    : Rose.Words.Word_16;
         E_Phentsize : Rose.Words.Word_16;
         E_Phnum     : Rose.Words.Word_16;
         E_Shentsize : Rose.Words.Word_16;
         E_Shnum     : Rose.Words.Word_16;
         E_Shstrndx  : Rose.Words.Word_16;
      end record;

   for Elf64_Header use
      record
         E_Ident     at 0 range 0 .. 127;
         E_Type      at 16 range 0 .. 15;
         E_Machine   at 18 range 0 .. 15;
         E_Version   at 20 range 0 .. 31;
         E_Entry     at 24 range 0 .. 63;
         E_Phoff     at 32 range 0 .. 63;
         E_Shoff     at 40 range 0 .. 63;
         E_Flags     at 48 range 0 .. 31;
         E_Ehsize    at 52 range 0 .. 15;
         E_Phentsize at 54 range 0 .. 15;
         E_Phnum     at 56 range 0 .. 15;
         E_Shentsize at 58 range 0 .. 15;
         E_Shnum     at 60 range 0 .. 15;
         E_Shstrndx  at 62 range 0 .. 15;
      end record;

   for Elf64_Header'Size use 64 * 8;

   function Class_Of (Ident : E_Identifier) return Natural
   is (Natural (Ident (EI_Class)));
   --  ELFCLASS32 or ELFCLASS64, if Ident is that of an ELF file; which of
   --  the two layouts the rest of its file header has.

   function Valid (Header : Elf32_Header) return Boolean;
   function Valid (Header : Elf64_Header) return Boolean;
   --  The header is that of a little-endian ELF file of the current
   --  version, of the class of the record.  It may be for another machine
   --  (This_Machine), and nothing else about it is checked: see
   --  Elf.Segments for the program headers.

   type Program_Header_Type is new Rose.Words.Word_32;

   --  constants for P_Type
   PT_NULL    : constant Program_Header_Type := 0;
   PT_LOAD    : constant Program_Header_Type := 1;
   PT_DYNAMIC : constant Program_Header_Type := 2;
   PT_INTERP  : constant Program_Header_Type := 3;
   PT_NOTE    : constant Program_Header_Type := 4;
   PT_SHLIB   : constant Program_Header_Type := 5;
   PT_PHDR    : constant Program_Header_Type := 6;
   PT_LOPROC  : constant Program_Header_Type := 16#7000_0000#;
   PT_HIPROC  : constant Program_Header_Type := 16#7FFF_FFFF#;

   --  constants for P_Flags
   PF_X : constant := 1;
   PF_W : constant := 2;
   PF_R : constant := 4;

   type Elf32_Program_Header is
      record
         P_Type    : Program_Header_Type;
         P_Offset  : Rose.Words.Word_32;
         P_VAddr   : Elf32_Address;
         P_PAddr   : Elf32_Address;
         P_FileSz  : Rose.Words.Word_32;
         P_MemSz   : Rose.Words.Word_32;
         P_Flags   : Rose.Words.Word_32;
         P_Align   : Rose.Words.Word_32;
      end record;

   for Elf32_Program_Header use
      record
         P_Type    at 0 range 0 .. 31;
         P_Offset  at 4 range 0 .. 31;
         P_VAddr   at 8 range 0 .. 31;
         P_PAddr   at 12 range 0 .. 31;
         P_FileSz  at 16 range 0 .. 31;
         P_MemSz   at 20 range 0 .. 31;
         P_Flags   at 24 range 0 .. 31;
         P_Align   at 28 range 0 .. 31;
      end record;

   for Elf32_Program_Header'Size use 32 * 8;

   type Elf64_Program_Header is
      record
         P_Type    : Program_Header_Type;
         P_Flags   : Rose.Words.Word_32;
         P_Offset  : Rose.Words.Word_64;
         P_VAddr   : Elf64_Address;
         P_PAddr   : Elf64_Address;
         P_FileSz  : Rose.Words.Word_64;
         P_MemSz   : Rose.Words.Word_64;
         P_Align   : Rose.Words.Word_64;
      end record;

   for Elf64_Program_Header use
      record
         P_Type    at 0 range 0 .. 31;
         P_Flags   at 4 range 0 .. 31;
         P_Offset  at 8 range 0 .. 63;
         P_VAddr   at 16 range 0 .. 63;
         P_PAddr   at 24 range 0 .. 63;
         P_FileSz  at 32 range 0 .. 63;
         P_MemSz   at 40 range 0 .. 63;
         P_Align   at 48 range 0 .. 63;
      end record;

   for Elf64_Program_Header'Size use 56 * 8;

private

   use type System.Storage_Elements.Storage_Element;
   use type Rose.Words.Word_32;

   function Valid (Header : Elf32_Header) return Boolean
   is (Header.E_Ident (0 .. 3) = Magic (0 .. 3)
       and then Header.E_Ident (EI_Class) = ELFCLASS32
       and then Header.E_Ident (EI_Data) = ELFDATA2LSB
       and then Header.E_Ident (EI_Version) = EV_Current
       and then Header.E_Version = EV_Current);

   function Valid (Header : Elf64_Header) return Boolean
   is (Header.E_Ident (0 .. 3) = Magic (0 .. 3)
       and then Header.E_Ident (EI_Class) = ELFCLASS64
       and then Header.E_Ident (EI_Data) = ELFDATA2LSB
       and then Header.E_Ident (EI_Version) = EV_Current
       and then Header.E_Version = EV_Current);

end Rose.Formats.ELF;
