with System.Storage_Elements;

with Rose.Formats.ELF;
with Rose.Limits;
with Rose.Objects;

with Rose.Console_IO;
with Rose.Interfaces.Processes.Segment;
with Rose.Interfaces.Storage.Region.Client;
with Rose.Trace;

with Elf.Headers;
with Elf.Segments;

package body Elf.Loader is

   Read_Buffer    : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size);
   type Elf32_Header_Array is
     array (Positive range <>) of Rose.Formats.ELF.Elf32_Program_Header;
   type Elf64_Header_Array is
     array (Positive range <>) of Rose.Formats.ELF.Elf64_Program_Header;

   Headers_32     : Elf32_Header_Array
     (1 .. Elf.Segments.Max_Program_Headers);
   Headers_64     : Elf64_Header_Array
     (1 .. Elf.Segments.Max_Program_Headers);
   Entry_Buffer   : Elf.Segments.Entry_Array
     (1 .. Elf.Segments.Max_Program_Headers);
   Segment_Buffer : Elf.Segments.Segment_List;
   Copy_Buffer    : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size);
   --  A page of the image, its program headers as the image has them and
   --  in one form for either class, and the segments they describe, here
   --  rather than on the stack, which is a page in the boot servers
   --  (#1004). Elf loads one program at a time.

   use Rose.Interfaces.Storage.Region.Client;
   use Rose.Interfaces.Storage.Region_Access.Client;
   use Rose.Interfaces.Processes.Process.Client;
   use Rose.Interfaces.Storage.Bank.Client;

   --  Reserving a region costs the store only its page ids: a page is
   --  given space on a device when it is first written (#246), so the
   --  stack and the heap use the backing store only for the pages that
   --  the program writes.

   Stack_Bound : constant := 16#E000_0000#;
   Stack_Size  : constant := 16#0004_0000#;
   Stack_Base  : constant := Stack_Bound - Stack_Size;

   Heap_Base   : constant := 16#4000_0000#;
   Heap_Bound  : constant := 16#C000_0000#;
   Heap_Size   : constant := Heap_Bound - Heap_Base;
   --  Each program's heap starts empty at Heap_Base, and grows when the
   --  program asks (interfaces/heap.idl), up to Heap_Bound (#759). The
   --  heap stops where the window for shared regions starts
   --  (Rose.Shared_Regions), which is below the stack.

   procedure Hand_Over
     (Process       : Process_Client;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : in out Region_Client;
      Flags         : Rose.Words.Word;
      Success       : out Boolean);
   --  Add Region to Process as a private segment. If mem takes it, it is
   --  the process's, and elf forgets it rather than closing it, which
   --  would release it (#403). If mem refuses it, as it does a segment
   --  that overlaps another (#970), elf closes it, which releases it, and
   --  Success is False.

   procedure Read
     (Region : Region_Access_Client;
      Base   : Rose.Objects.Object_Id;
      Offset : System.Storage_Elements.Storage_Count;
      Item   : System.Address;
      Size   : System.Storage_Elements.Storage_Count);

   procedure Scan_Program_Headers
     (Bank      : Bank_Client;
      Region     : Region_Access_Client;
      Base       : Rose.Objects.Object_Id;
      Process    : Process_Client;
      Info       : Elf.Headers.Header_Info;
      Image_Size : Rose.Words.Word_64;
      Success    : out Boolean);
   --  Add the segments of the image to Process.  The headers are not
   --  trusted: Success is False if they are not valid (see Elf.Segments),
   --  or if the entry point is not in an executable segment.

   procedure Process_Program_Header
     (Top_Bank    : Bank_Client;
      Image_Region : Region_Access_Client;
      Process      : Process_Client;
      Base_Object  : Rose.Objects.Object_Id;
      Segment_Type : Rose.Formats.ELF.Program_Header_Type;
      File_Offset  : Rose.Formats.ELF.Elf32_Address;
      V_Address    : Rose.Formats.ELF.Elf32_Address;
      File_Size    : Rose.Words.Word_32;
      Memory_Size  : Rose.Words.Word_32;
      Readable     : Boolean;
      Writable     : Boolean;
      Executable   : Boolean;
      Success      : out Boolean);
   --  Success is False if the store has no space for the segment's pages
   --  (#945).

   ---------------
   -- Hand_Over --
   ---------------

   procedure Hand_Over
     (Process       : Process_Client;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : in out Region_Client;
      Flags         : Rose.Words.Word;
      Success       : out Boolean)
   is
   begin
      Add_Private_Segment
        (Item          => Process,
         Virtual_Base  => Virtual_Base,
         Virtual_Bound => Virtual_Bound,
         Region        => Region,
         Flags         => Flags);

      Success := not Rose.Interfaces.Processes.Process.Client.Has_Error;

      if Success then
         Forget (Region);
      else
         Rose.Console_IO.Put_Line ("elf: segment refused");
         Close (Region);
      end if;
   end Hand_Over;

   --------------------
   -- Load_Elf_Image --
   --------------------

   procedure Load_Elf_Image
     (Process : Rose.Interfaces.Processes.Process.Client.Process_Client;
      Bank   : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Image   : Region_Access_Client;
      Start   : out Rose.Words.Word;
      Success : out Boolean)
   is
      use type Rose.Objects.Object_Id;
      use type Rose.Words.Word_64;
      use type System.Storage_Elements.Storage_Offset;
      Header_32   : Rose.Formats.ELF.Elf32_Header;
      Header_64   : Rose.Formats.ELF.Elf64_Header;
      Info        : Elf.Headers.Header_Info;
      Valid       : Boolean;
      Base, Bound : Rose.Objects.Object_Id;
      Image_Size  : Rose.Words.Word_64;
   begin
      Get_Range (Image, Base, Bound);
      Success := True;

      --  The size of the image, with room to spare in a Word_64 for the
      --  validation of what the headers say.

      Image_Size :=
        (if Bound > Base
         then Rose.Words.Word_64'Min (Rose.Words.Word_64 (Bound - Base),
                                      2 ** 32)
              * Rose.Limits.Page_Size
         else 0);

      if Image_Size
        < Rose.Formats.ELF.Elf32_Header'Size / System.Storage_Unit
      then
         Rose.Console_IO.Put_Line ("elf: image is too small");
         Success := False;
         return;
      end if;

      --  The identification says the class, which says how the rest of
      --  the file header is laid out (#1763).

      Read (Image, Base, 0,
            Header_32'Address, Header_32'Size / System.Storage_Unit);

      if Rose.Formats.ELF.Class_Of (Header_32.E_Ident)
        = Rose.Formats.ELF.ELFCLASS64
      then
         if Image_Size
           < Rose.Formats.ELF.Elf64_Header'Size / System.Storage_Unit
         then
            Rose.Console_IO.Put_Line ("elf: image is too small");
            Success := False;
            return;
         end if;

         Read (Image, Base, 0,
               Header_64'Address, Header_64'Size / System.Storage_Unit);
         Valid := Rose.Formats.ELF.Valid (Header_64);
         Info := Elf.Headers.To_Info (Header_64);
      else
         Valid := Rose.Formats.ELF.Valid (Header_32);
         Info := Elf.Headers.To_Info (Header_32);
      end if;

      Rose.Trace.Event ("header read");
      if not Valid
        or else not Elf.Segments.Table_Fits (Info, Image_Size)
      then
         Rose.Console_IO.Put_Line ("elf: invalid header");
         Success := False;
         return;
      end if;

      if not Elf.Headers.For_This_Machine (Info) then
         Rose.Console_IO.Put_Line ("elf: image is for another machine");
         Success := False;
         return;
      end if;

      Scan_Program_Headers
        (Bank, Image, Base, Process, Info, Image_Size, Success);
      if not Success then
         return;
      end if;

      --  The entry point is in an executable segment, which is below the
      --  stack (Scan_Program_Headers), so it fits in a Word.

      Start := Rose.Words.Word (Info.Entry_Point);
      Rose.Trace.Event ("segments added");

      --  The stack and the heap belong to the process: mem releases them
      --  when it is gone (Hand_Over).

      declare
         use type Rose.Words.Word;
         Region : Rose.Interfaces.Storage.Region.Client.Region_Client :=
           Reserve_Storage
             (Bank, Rose.Words.Word_64 (Stack_Size));
      begin
         Hand_Over
           (Process       => Process,
            Virtual_Base  => Stack_Base / Rose.Limits.Page_Size,
            Virtual_Bound => Stack_Bound / Rose.Limits.Page_Size,
            Region        => Region,
            Flags         =>
              Rose.Interfaces.Processes.Segment.Segment_Readable
            + Rose.Interfaces.Processes.Segment.Segment_Writable,
            Success       => Success);
         if not Success then
            return;
         end if;
         Rose.Trace.Event ("stack added");
      end;

      declare
         use type Rose.Words.Word;
         Region : Rose.Interfaces.Storage.Region.Client.Region_Client :=
           Reserve_Storage
             (Bank, Rose.Words.Word_64 (Heap_Size));
      begin
         Hand_Over
           (Process       => Process,
            Virtual_Base  => Heap_Base / Rose.Limits.Page_Size,
            Virtual_Bound => Heap_Bound / Rose.Limits.Page_Size,
            Region        => Region,
            Flags         =>
              Rose.Interfaces.Processes.Segment.Segment_Readable
            + Rose.Interfaces.Processes.Segment.Segment_Writable
            + Rose.Interfaces.Processes.Segment.Segment_Resizable,
            Success       => Success);
         if not Success then
            return;
         end if;
         Rose.Trace.Event ("heap added");
      end;
   end Load_Elf_Image;

   ----------------------------
   -- Process_Program_Header --
   ----------------------------

   procedure Process_Program_Header
     (Top_Bank    : Bank_Client;
      Image_Region : Region_Access_Client;
      Process      : Process_Client;
      Base_Object  : Rose.Objects.Object_Id;
      Segment_Type : Rose.Formats.ELF.Program_Header_Type;
      File_Offset  : Rose.Formats.ELF.Elf32_Address;
      V_Address    : Rose.Formats.ELF.Elf32_Address;
      File_Size    : Rose.Words.Word_32;
      Memory_Size  : Rose.Words.Word_32;
      Readable     : Boolean;
      Writable     : Boolean;
      Executable   : Boolean;
      Success      : out Boolean)
   is
      use type Rose.Objects.Object_Id;
      use Rose.Words;
      use Rose.Formats.ELF;
      Segment_Base  : Rose.Objects.Object_Id;
      Segment_Bound : Rose.Objects.Object_Id;
      Virtual_Bound : constant Word := Word (V_Address + Memory_Size);
      Page_Bound    : constant Word :=
                        (Virtual_Bound + Rose.Limits.Page_Size - 1)
                        / Rose.Limits.Page_Size;
      --  The page after the segment's last one. A segment that ends on a
      --  page boundary doesn't reach the next page, which may be the
      --  start of the next segment.
      Flags         : Word;
   begin
      Success := True;

      case Segment_Type is
         when PT_LOAD =>
            Flags :=
              (if Readable
               then Rose.Interfaces.Processes.Segment.Segment_Readable else 0)
              + (if Writable
                 then Rose.Interfaces.Processes.Segment
                   .Segment_Writable else 0)
              + (if Executable
                 then Rose.Interfaces.Processes.Segment.Segment_Executable
                 else 0);

            --  A read-only segment is mapped from the program's image,
            --  which all its processes share, and which none of them
            --  owns. A writable one has storage of its own, which elf
            --  hands to the process (#403). Mem refuses a segment that
            --  overlaps another (#970), and the launch fails.

            if not Writable then
               Add_Segment
                 (Item          => Process,
                  Virtual_Base  => Word (V_Address / Rose.Limits.Page_Size),
                  Virtual_Bound => Page_Bound,
                  Region        => Image_Region,
                  Region_Offset => Word (File_Offset),
                  Flags         => Flags);
               if Rose.Interfaces.Processes.Process.Client.Has_Error then
                  Rose.Console_IO.Put_Line ("elf: segment refused");
                  Success := False;
               end if;
            else
               declare
                  Region : Region_Client :=
                             Reserve_Storage
                               (Top_Bank, Word_64 (Memory_Size));
                  Offset      : Word_32 := 0;
                  Image_Start : constant Rose.Objects.Object_Id :=
                                  Rose.Objects.Object_Id
                                    (File_Offset / Rose.Limits.Page_Size);
                  Page_Offset : Rose.Objects.Object_Id;
                  Page        : System.Storage_Elements.Storage_Array
                    renames Copy_Buffer;
               begin
                  Rose.Trace.Event ("storage reserved, bytes ",
                                    Natural (Memory_Size));

                  Get_Range (Region, Segment_Base, Segment_Bound);

                  while Offset < File_Size loop
                     Page_Offset :=
                       Rose.Objects.Object_Id (Offset / Rose.Limits.Page_Size);
                     Get (Image_Region,
                          Base_Object + Image_Start + Page_Offset, Page);
                     Put (Region, Segment_Base + Page_Offset, Page);

                     --  A process with pages missing is not started. Elf
                     --  still owns the region, so closing it releases it.

                     if Rose.Interfaces.Storage.Region.Client.Has_Error then
                        Rose.Console_IO.Put_Line
                          ("elf: no space for a segment");
                        Close (Region);
                        Success := False;
                        return;
                     end if;

                     Offset := Offset + Rose.Limits.Page_Size;
                  end loop;
                  Rose.Trace.Event ("segment copied, bytes ",
                                    Natural (File_Size));

                  Hand_Over
                    (Process       => Process,
                     Virtual_Base  => Word (V_Address / Rose.Limits.Page_Size),
                     Virtual_Bound => Page_Bound,
                     Region        => Region,
                     Flags         => Flags,
                     Success       => Success);
               end;
            end if;

         when others =>
            null;
      end case;
   end Process_Program_Header;

   ----------
   -- Read --
   ----------

   procedure Read
     (Region : Region_Access_Client;
      Base   : Rose.Objects.Object_Id;
      Offset : System.Storage_Elements.Storage_Count;
      Item   : System.Address;
      Size   : System.Storage_Elements.Storage_Count)
   is
      use Rose.Objects;
      use System.Storage_Elements;
      Page       : Object_Id := Base
        + Object_Id (Offset / Rose.Limits.Page_Size);
      Last       : Storage_Count := 0;
      Remaining  : Storage_Count := Size;
      Storage    : Storage_Array (1 .. Size);
      pragma Import (Ada, Storage);
      for Storage'Address use Item;
      Buffer     : Storage_Array renames Read_Buffer;
      Buf_Offset : Storage_Count := Offset mod Rose.Limits.Page_Size + 1;
   begin

      while Last < Size loop
         Get (Region, Page, Buffer);

         if Remaining <= Buffer'Last - Buf_Offset then
            Storage (Last + 1 .. Last + Remaining) :=
              Buffer (Buf_Offset .. Remaining);
            return;
         end if;

         Storage (Last + Buf_Offset .. Last + Buffer'Last) :=
           Buffer (Buf_Offset .. Buffer'Last);
         Page := Page + 1;
         Last := Last + Buffer'Last;
         Remaining := Remaining - Buffer'Last;
         Buf_Offset := 1;
      end loop;
   end Read;

   --------------------------
   -- Scan_Program_Headers --
   --------------------------

   procedure Scan_Program_Headers
     (Bank      : Bank_Client;
      Region     : Region_Access_Client;
      Base       : Rose.Objects.Object_Id;
      Process    : Process_Client;
      Info       : Elf.Headers.Header_Info;
      Image_Size : Rose.Words.Word_64;
      Success    : out Boolean)
   is
      use System.Storage_Elements;
      PH_Count : constant Natural := Info.Table_Count;
      --  At most Elf.Segments.Max_Program_Headers, by Table_Fits.
      Entries  : Elf.Segments.Entry_Array renames
                   Entry_Buffer (1 .. PH_Count);
      List     : Elf.Segments.Segment_List renames Segment_Buffer;
   begin
      if Info.Class = Rose.Formats.ELF.ELFCLASS64 then
         declare
            PHs : Elf64_Header_Array renames Headers_64 (1 .. PH_Count);
         begin
            Read
              (Region => Region,
               Base   => Base,
               Offset => Storage_Count (Info.Table_Offset),
               Item   => PHs'Address,
               Size   => PHs'Size / System.Storage_Unit);
            for I in PHs'Range loop
               Entries (I) := Elf.Headers.To_Entry (PHs (I));
            end loop;
         end;
      else
         declare
            PHs : Elf32_Header_Array renames Headers_32 (1 .. PH_Count);
         begin
            Read
              (Region => Region,
               Base   => Base,
               Offset => Storage_Count (Info.Table_Offset),
               Item   => PHs'Address,
               Size   => PHs'Size / System.Storage_Unit);
            for I in PHs'Range loop
               Entries (I) := Elf.Headers.To_Entry (PHs (I));
            end loop;
         end;
      end if;

      Elf.Segments.Describe
        (Entries, Image_Size, Stack_Base, List, Success);
      if not Success then
         Rose.Console_IO.Put_Line ("elf: invalid program headers");
         return;
      end if;

      if not Elf.Segments.Contains (List, Info.Entry_Point) then
         Rose.Console_IO.Put_Line
           ("elf: the entry point is not in an executable segment");
         Success := False;
         return;
      end if;

      for I in 1 .. List.Count loop
         declare
            Item : Elf.Segments.Segment renames List.Items (I);
         begin
            Process_Program_Header
              (Top_Bank    => Bank,
               Image_Region => Region,
               Process      => Process,
               Base_Object  => Base,
               Segment_Type => Rose.Formats.ELF.PT_LOAD,
               File_Offset  => Item.File_Offset,
               V_Address    => Item.Virtual_Address,
               File_Size    => Item.File_Size,
               Memory_Size  => Item.Memory_Size,
               Readable     => Item.Readable,
               Writable     => Item.Writable,
               Executable   => Item.Executable,
               Success      => Success);
         end;
         exit when not Success;
      end loop;
   end Scan_Program_Headers;

end Elf.Loader;
