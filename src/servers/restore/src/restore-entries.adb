with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Limits;

package body Restore.Entries is

   use Rose.Interfaces.Checkpoints.Log_Reader.Client;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;

   Page   : System.Storage_Elements.Storage_Array (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;

   Kernel_Header : Rose.Checkpoints.Kernel_Table_Header
     with Import, Address => Page'Address;
   Store_Header  : Rose.Checkpoints.Store_Table_Header
     with Import, Address => Page'Address;
   Mem_Header    : Rose.Checkpoints.Mem_Table_Header
     with Import, Address => Page'Address;

   function Read
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Index    : Positive)
      return Boolean;
   --  Read page Index of the entry at Location into Page.

   -----------------
   -- Find_Layout --
   -----------------

   procedure Find_Layout
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Layout   : out Entry_Layout;
      Status   : out Layout_Status)
   is
      Store_Last : Natural;
      Found_At   : Natural;
   begin
      Layout := (others => <>);
      Layout.Page_Count := Page_Count (Reader, Location);

      Found_At :=
        Find_Tables (Reader, Location, Rose.Checkpoints.Tables_Of_Kernel);

      if Found_At = 0
        or else not Read (Reader, Location, Found_At)
        or else Kernel_Header.Magic /= Rose.Checkpoints.Kernel_Table_Magic
      then
         Status := No_Kernel_Tables;
         return;
      end if;

      Layout.Kernel_First := Found_At;
      Layout.Kernel_Pages := Natural (Kernel_Header.Page_Count);

      if Layout.Kernel_Pages = 0
        or else Layout.Kernel_First + Layout.Kernel_Pages - 1
          >= Layout.Page_Count
        or else not Read
          (Reader, Location, Layout.Kernel_First + Layout.Kernel_Pages)
        or else Store_Header.Magic /= Rose.Checkpoints.Store_Table_Magic
      then
         Status := No_Store_Tables;
         return;
      end if;

      Layout.Store_Pages := Natural (Store_Header.Page_Count);
      Store_Last :=
        Layout.Kernel_First + Layout.Kernel_Pages + Layout.Store_Pages - 1;

      if Layout.Store_Pages = 0
        or else Store_Last >= Layout.Page_Count
      then
         Status := No_Store_Tables;
         return;
      end if;

      --  The memory server's tables come after its pages and index pages,
      --  which come after the storage server's tables.

      Found_At :=
        Find_Tables (Reader, Location, Rose.Checkpoints.Tables_Of_Mem);

      if Found_At <= Store_Last
        or else not Read (Reader, Location, Found_At)
        or else Mem_Header.Magic /= Rose.Checkpoints.Mem_Table_Magic
      then
         Status := No_Memory_Tables;
         return;
      end if;

      Layout.Mem_First := Found_At;
      Layout.Mem_Pages := Natural (Mem_Header.Page_Count);
      Layout.Mem_Records := Natural (Mem_Header.Process_Count);

      if Mem_Header.Version /= Rose.Checkpoints.Mem_Table_Version
        or else (Mem_Header.Flags and Rose.Checkpoints.Mem_Has_Index) = 0
      then
         Status := Other_Version;
         return;
      end if;

      if Layout.Mem_Pages
        /= 1 + Layout.Mem_Records + Natural (Mem_Header.Usage_Pages)
        or else Layout.Mem_First + Layout.Mem_Pages - 1 > Layout.Page_Count
      then
         Status := Runs_Past_Entry;
         return;
      end if;

      Layout.Has_Shared :=
        (Mem_Header.Flags and Rose.Checkpoints.Mem_Has_Shared_Pages) /= 0;
      Layout.Shared_First := Layout.Mem_First + Layout.Mem_Pages;

      if Layout.Has_Shared
        and then Layout.Shared_First > Layout.Page_Count
      then
         Status := Runs_Past_Entry;
         return;
      end if;

      Status := Found;
   end Find_Layout;

   ----------
   -- Read --
   ----------

   function Read
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Index    : Positive)
      return Boolean
   is
   begin
      Read_Page (Reader, Location, Index, Page);
      return not Has_Error;
   end Read;

end Restore.Entries;
