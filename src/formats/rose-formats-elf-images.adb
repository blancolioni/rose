with Rose.Addresses;

package body Rose.Formats.ELF.Images is

   --------------
   -- Is_Valid --
   --------------

   function Is_Valid (Image : Elf_Image) return Boolean is
      Header : Elf32_Header;
      pragma Import (Ada, Header);
      for Header'Address use Image.Base;
   begin
      return Valid (Header);
   end Is_Valid;

   ----------
   -- Load --
   ----------

   function Load
     (Base   : System.Address;
      Length : System.Storage_Elements.Storage_Count)
      return Elf_Image
   is
   begin
      return (Base, Length);
   end Load;

   -------------
   -- Machine --
   -------------

   function Machine (Image : Elf_Image) return E_Machines is
      Header : Elf32_Header;
      pragma Import (Ada, Header);
      for Header'Address use Image.Base;
   begin
      return Header.E_Machine;
   end Machine;

   --------------------------
   -- Scan_Program_Headers --
   --------------------------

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
   is
      use Rose.Addresses;
      Header : Elf32_Header;
      pragma Import (Ada, Header);
      for Header'Address use Image.Base;
      PH_Addr : constant System.Address :=
                  System'To_Address
                    (To_Virtual_Address (Image.Base)
                     + Virtual_Bytes (Header.E_Phoff));
      PH_Count : constant Rose.Words.Word_16 := Header.E_Phnum;
      PHs      : array (1 .. PH_Count) of Elf32_Program_Header;
      pragma Import (Ada, PHs);
      for PHs'Address use PH_Addr;
   begin
      for PH of PHs loop
         Process (Segment_Type => PH.P_Type,
                  File_Offset  => PH.P_Offset,
                  V_Address    => PH.P_VAddr,
                  File_Size    => PH.P_FileSz,
                  Memory_Size  => PH.P_MemSz,
                  Alignment    => PH.P_Align,
                  Readable     => (PH.P_Flags and PF_R) = PF_R,
                  Writable     => (PH.P_Flags and PF_W) = PF_W,
                  Executable   => (PH.P_Flags and PF_X) = PF_X);
      end loop;
   end Scan_Program_Headers;

   -------------------
   -- Start_Address --
   -------------------

   function Start_Address (Image : Elf_Image) return Elf32_Address is
      Header : Elf32_Header;
      pragma Import (Ada, Header);
      for Header'Address use Image.Base;
   begin
      return Header.E_Entry;
   end Start_Address;

end Rose.Formats.ELF.Images;
