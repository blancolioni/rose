with System.Storage_Elements;

generic
   with procedure Read
     (Offset : System.Storage_Elements.Storage_Count;
      Data   : out System.Storage_Elements.Storage_Array;
      Valid  : out Boolean);
   --  Fill Data from the ELF image, starting at Offset. Valid is False
   --  if that is not all in the image.
procedure Rose.Find_Elf_Section
  (Name   : String;
   Offset : out System.Storage_Elements.Storage_Count;
   Length : out System.Storage_Elements.Storage_Count;
   Found  : out Boolean);
--  Find the section Name, such as ".rose_command", which holds a
--  command's metadata (ADR 0002), in an ELF image that Read reads: its
--  offset in the image and its length. Found is False if the image isn't
--  ELF32 or ELF64, has no such section, or gives an offset or a size
--  that doesn't fit in 32 bits, which is beyond any image (#1769), or in
--  a Storage_Count (#2340). It never raises for a malformed image:
--  florist runs it on archives before their signatures are checked.
--  Exec finds an installed program's metadata with it, and florist a
--  package's commands' metadata in their executables (#2082).
