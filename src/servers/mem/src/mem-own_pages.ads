with System;

private package Mem.Own_Pages is

   --  A table of mem's that grows: it has a fixed address, with room
   --  after it for as large as it can get, and mem maps pages of its own
   --  there as it grows, as it does for the page table (#998). The
   --  process table and the log index grow in this way (#1466).

   type Own_Table is
      record
         Base   : System.Address;
         Mapped : Natural := 0;
      end record;
   --  Mapped is how many bytes from Base have pages: none, to start with.

   procedure Extend
     (Table   : in out Own_Table;
      Bytes   : Natural;
      Success : out Boolean);
   --  Map pages at the end of Table until it has at least Bytes, and fill
   --  them with zeros. Success is False if mem has no more pages; the
   --  pages that it did map stay mapped, and are counted. It writes
   --  nothing to the console, since mem may be serving a launch (#915).

end Mem.Own_Pages;
