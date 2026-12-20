with Rose.Addresses;

package body Rose.Formats.ELF.Images is

   use type Rose.Words.Word_64;
   use type System.Storage_Elements.Storage_Count;

   Below_4_GB : constant Rose.Words.Word_64 := 2 ** 32;

   -----------
   -- Class --
   -----------

   function Class (Image : Elf_Image) return Natural is
      Header : Elf32_Header;
      pragma Import (Ada, Header);
      for Header'Address use Image.Base;
   begin
      return Class_Of (Header.E_Ident);
   end Class;

   ----------
   -- Fits --
   ----------

   function Fits (Image : Elf_Image) return Boolean is
   begin
      if Class (Image) /= ELFCLASS64 then
         return True;
      end if;

      declare
         use Rose.Addresses;
         Header : Elf64_Header;
         pragma Import (Ada, Header);
         for Header'Address use Image.Base;
         PH_Addr : constant System.Address :=
                     System'To_Address
                       (To_Virtual_Address (Image.Base)
                        + Virtual_Bytes (Header.E_Phoff));
         PHs     : array (1 .. Header.E_Phnum) of Elf64_Program_Header;
         pragma Import (Ada, PHs);
         for PHs'Address use PH_Addr;
      begin
         if Header.E_Entry >= Below_4_GB then
            return False;
         end if;

         for PH of PHs loop
            if PH.P_Type = PT_LOAD
              and then (PH.P_Offset >= Below_4_GB
                        or else PH.P_FileSz > Below_4_GB - PH.P_Offset
                        or else PH.P_VAddr >= Below_4_GB
                        or else PH.P_MemSz > Below_4_GB - PH.P_VAddr
                        or else PH.P_Align >= Below_4_GB)
            then
               return False;
            end if;
         end loop;

         return True;
      end;
   end Fits;

   --------------
   -- Is_Valid --
   --------------

   function Is_Valid (Image : Elf_Image) return Boolean is
      Header_32 : Elf32_Header;
      pragma Import (Ada, Header_32);
      for Header_32'Address use Image.Base;
      Header_64 : Elf64_Header;
      pragma Import (Ada, Header_64);
      for Header_64'Address use Image.Base;
   begin
      if Image.Length < Elf32_Header'Size / System.Storage_Unit then
         return False;
      elsif Class_Of (Header_32.E_Ident) /= ELFCLASS64 then
         return Valid (Header_32);
      elsif Image.Length < Elf64_Header'Size / System.Storage_Unit then
         return False;
      else
         return Valid (Header_64);
      end if;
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
      --  The machine is at the same place in both classes.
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
   begin
      if Class (Image) = ELFCLASS64 then
         declare
            Header : Elf64_Header;
            pragma Import (Ada, Header);
            for Header'Address use Image.Base;
            PH_Addr : constant System.Address :=
                        System'To_Address
                          (To_Virtual_Address (Image.Base)
                           + Virtual_Bytes (Header.E_Phoff));
            PHs     : array (1 .. Header.E_Phnum) of Elf64_Program_Header;
            pragma Import (Ada, PHs);
            for PHs'Address use PH_Addr;
         begin
            --  Each value of a loadable segment is below 4 GB (Fits); a
            --  segment that isn't loaded is passed on, and not used.

            for PH of PHs loop
               Process
                 (Segment_Type => PH.P_Type,
                  File_Offset  =>
                    Elf32_Address (PH.P_Offset mod Below_4_GB),
                  V_Address    =>
                    Elf32_Address (PH.P_VAddr mod Below_4_GB),
                  File_Size    =>
                    Rose.Words.Word_32 (PH.P_FileSz mod Below_4_GB),
                  Memory_Size  =>
                    Rose.Words.Word_32 (PH.P_MemSz mod Below_4_GB),
                  Alignment    =>
                    Rose.Words.Word_32 (PH.P_Align mod Below_4_GB),
                  Readable     => (PH.P_Flags and PF_R) = PF_R,
                  Writable     => (PH.P_Flags and PF_W) = PF_W,
                  Executable   => (PH.P_Flags and PF_X) = PF_X);
            end loop;
         end;
      else
         declare
            Header : Elf32_Header;
            pragma Import (Ada, Header);
            for Header'Address use Image.Base;
            PH_Addr : constant System.Address :=
                        System'To_Address
                          (To_Virtual_Address (Image.Base)
                           + Virtual_Bytes (Header.E_Phoff));
            PHs     : array (1 .. Header.E_Phnum) of Elf32_Program_Header;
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
         end;
      end if;
   end Scan_Program_Headers;

   -------------------
   -- Start_Address --
   -------------------

   function Start_Address (Image : Elf_Image) return Elf32_Address is
   begin
      if Class (Image) = ELFCLASS64 then
         declare
            Header : Elf64_Header;
            pragma Import (Ada, Header);
            for Header'Address use Image.Base;
         begin
            return Elf32_Address (Header.E_Entry mod Below_4_GB);
         end;
      else
         declare
            Header : Elf32_Header;
            pragma Import (Ada, Header);
            for Header'Address use Image.Base;
         begin
            return Header.E_Entry;
         end;
      end if;
   end Start_Address;

end Rose.Formats.ELF.Images;
