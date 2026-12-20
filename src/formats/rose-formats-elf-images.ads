with System.Storage_Elements;

with Rose.Words;

package Rose.Formats.ELF.Images is

   --  The kernel's reader of the boot modules, which are ELF images that
   --  the boot loader put in memory.

   type Elf_Image is private;

   function Load
     (Base   : System.Address;
      Length : System.Storage_Elements.Storage_Count)
      return Elf_Image;

   function Is_Valid (Image : Elf_Image) return Boolean;
   --  The image has a Valid header.

   function Machine (Image : Elf_Image) return E_Machines
     with Pre => Is_Valid (Image);
   --  The machine that the image is for, which a boot module the kernel
   --  can run shares with the kernel (This_Machine).

   function Start_Address (Image : Elf_Image) return Elf32_Address
     with Pre => Is_Valid (Image);

   procedure Scan_Program_Headers
     (Image   : Elf_Image;
      Process : not null access
        procedure (Segment_Type : Program_Header_Type;
                   File_Offset  : Elf32_Address;
                   V_Address    : Elf32_Address;
                   File_Size    : Rose.Words.Word_32;
                   Memory_Size  : Rose.Words.Word_32;
                   Alignment    : Rose.Words.Word_32;
                   Readable     : Boolean;
                   Writable     : Boolean;
                   Executable   : Boolean))
     with Pre => Is_Valid (Image);

private

   type Elf_Image is
      record
         Base   : System.Address;
         Length : System.Storage_Elements.Storage_Count;
      end record;

end Rose.Formats.ELF.Images;
