package Mem.Cleaning is

   --  Cleaning the checkpoint log (ADR 0064, section 5). mem frees the
   --  log's oldest segments as the system runs, copying forward the
   --  pages in them that are still live, which their summaries name.
   --  Until #1605 these do nothing, and the log fills.

   procedure Clean;
   --  A round of cleaning, after the log server has committed an entry.

   procedure Prepare_Checkpoint;
   --  Before mem writes its part of a checkpoint: if entries can be freed,
   --  every shared page that has been written is saved again.

   procedure Free_Cleaned;
   --  mem has written its part of a checkpoint: ask the log server to
   --  free the entries that have been cleaned when it commits.

end Mem.Cleaning;
