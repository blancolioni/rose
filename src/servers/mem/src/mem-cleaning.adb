package body Mem.Cleaning is

   --  ADR 0064 replaces the circular log that this package cleaned with
   --  segments, which mem cleans from their summaries (#1605). Until
   --  then nothing is cleaned, and the log fills.

   -----------
   -- Clean --
   -----------

   procedure Clean is
   begin
      null;
   end Clean;

   ------------------
   -- Free_Cleaned --
   ------------------

   procedure Free_Cleaned is
   begin
      null;
   end Free_Cleaned;

   ------------------------
   -- Prepare_Checkpoint --
   ------------------------

   procedure Prepare_Checkpoint is
   begin
      null;
   end Prepare_Checkpoint;

end Mem.Cleaning;
