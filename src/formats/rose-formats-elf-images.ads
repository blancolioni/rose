with System.Storage_Elements;

with Rose.Words;

package Rose.Formats.ELF.Images is

   --  The kernel's reader of the boot modules, which are ELF images that
   --  the boot loader put in memory.  A boot module has the kernel's own
   --  class (This_Class), and lies below 4 GB like every process (ADR
   --  0069, decision 2), so what it says of its segments is given in 32
   --  bits whatever the class (#1763).

   type Elf_Image is private;

   function Load
     (Base   : System.Address;
      Length : System.Storage_Elements.Storage_Count)
      return Elf_Image;

   function Is_Valid (Image : Elf_Image) return Boolean;
   --  The image has a Valid header of either class.

   function Class (Image : Elf_Image) return Natural
     with Pre => Is_Valid (Image);
   --  ELFCLASS32 or ELFCLASS64.

   function Machine (Image : Elf_Image) return E_Machines
     with Pre => Is_Valid (Image);
   --  The machine that the image is for.  A boot module that the kernel
   --  can run has the kernel's machine and class (This_Machine and
   --  This_Class).

   function Fits (Image : Elf_Image) return Boolean
     with Pre => Is_Valid (Image) and then Class (Image) = This_Class;
   --  The entry point and the loadable segments of the image, in the image
   --  and in memory, are below 4 GB, as an image of ELFCLASS32 always is.

   function Start_Address (Image : Elf_Image) return Elf32_Address
     with Pre => Is_Valid (Image) and then Class (Image) = This_Class
                 and then Fits (Image);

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
     with Pre => Is_Valid (Image) and then Class (Image) = This_Class
                 and then Fits (Image);
   --  Process each program header of the image, in the layout of the
   --  kernel's class.

private

   type Elf_Image is
      record
         Base   : System.Address;
         Length : System.Storage_Elements.Storage_Count;
      end record;

end Rose.Formats.ELF.Images;
