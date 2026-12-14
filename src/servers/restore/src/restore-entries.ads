with Rose.Words;

with Rose.Interfaces.Checkpoints.Log_Reader.Client;

package Restore.Entries is

   --  Where the parts of a checkpoint log entry are (Rose.Checkpoints).
   --  Pages are numbered from 1, as Log_Reader.Read_Page numbers them.
   --  Batches of the memory server's pages paged out between checkpoints
   --  come before the kernel's tables, and the memory server's tables
   --  come after its pages and index pages (ADR 0028). The log's segment
   --  summaries tag each page, and Log_Reader.Find_Tables finds the first
   --  page of each server's tables by its tag (ADR 0064, section 2).

   type Entry_Layout is
      record
         Page_Count   : Natural := 0;
         --  The entry's pages, not counting its header.
         Kernel_First : Positive := 1;
         --  The first page of the kernel's tables.  The pages before it
         --  are pages that the memory server paged out between
         --  checkpoints.
         Kernel_Pages : Natural := 0;
         Store_Pages  : Natural := 0;
         --  The storage server's tables follow the kernel's.  Kernel_Pages
         --  is 0 if the kernel's tables weren't found.
         Mem_First    : Positive := 1;
         Mem_Pages    : Natural := 0;
         Mem_Records  : Natural := 0;
         --  The memory server's tables, whose first Mem_Records pages
         --  after the header are its process records, and the rest its
         --  table of segment usage, which mem reads itself.  The pages
         --  between the storage server's tables and Mem_First are the
         --  checkpoint's pages and index pages.
         Has_Shared   : Boolean := False;
         Shared_First : Positive := 1;
         --  The first shared header page, if Has_Shared.
      end record;

   type Layout_Status is
     (Found,
      Other_Version,
      --  The memory server's tables are at Mem_First, but they are not
      --  the version this restore reads, or have no index (ADR 0028), so
      --  nothing else is known.
      No_Kernel_Tables,
      No_Store_Tables,
      No_Memory_Tables,
      Runs_Past_Entry);

   procedure Find_Layout
     (Reader   : Rose.Interfaces.Checkpoints.Log_Reader.Client
                   .Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Layout   : out Entry_Layout;
      Status   : out Layout_Status);
   --  Find the parts of the entry at Location.  Only the tables' header
   --  pages are read, and only their magic numbers and counts are
   --  checked.  Once the kernel's tables are found, Kernel_First and
   --  Kernel_Pages are set, whatever Status is.

end Restore.Entries;
