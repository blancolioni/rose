with System.Storage_Elements;

with Rose.Addresses;
with Rose.Checkpoints;
with Rose.Limits;
with Rose.Words;

with Mem.Log_Index;
with Mem.Page_Log;
with Mem.Segment_Usage;
with Mem.Shared_Pages;
with Mem.Virtual_Map;

package body Mem.Cleaning is

   use Rose.Words;
   use type Rose.Checkpoints.Log_Tag_Kind;

   Summary_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   Summary        : Rose.Checkpoints.Summary_Page
     with Import, Address => Summary_Buffer'Address;
   --  The summary of the segment being cleaned.

   Header_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   Header        : Rose.Checkpoints.Log_Entry_Header
     with Import, Address => Header_Buffer'Address;
   --  An entry header, read to stamp its segments.

   Table_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   Table_Header : Rose.Checkpoints.Mem_Table_Header
     with Import, Address => Table_Buffer'Address;
   --  A page of mem's tables, read by Load_Usage.

   Current   : Natural := 0;
   Next_Slot : Positive := 1;
   --  The segment being cleaned, or 0, and the first of its pages that
   --  hasn't been dealt with. A round that stops in a segment carries on
   --  from there in the next round.

   Asked : Boolean := False;
   --  mem's part of the checkpoint being committed asked the log to free
   --  the segments that are marked as freeing.

   Max_Stamp_Steps : constant := 64;
   --  How many entry headers a round reads back from the last, to stamp
   --  their segments.

   function Better
     (Segment  : Natural;
      Than     : Natural;
      Sequence : Word_64)
      return Boolean;
   --  Cleaning Segment gives back more for its cost than cleaning Than,
   --  when the last committed entry is Sequence.

   function Choose (Sequence : Word_64) return Natural;
   --  The segment to clean next, or 0 if none is worth it.

   procedure Clean_Current (Done : out Boolean);
   --  Copy forward the live pages of segment Current, from Next_Slot on.
   --  Done is True if they all have been.

   procedure Stamp_Entries (Space : Mem.Page_Log.Log_Space);
   --  Stamp the segments of the entries committed since the last ones
   --  stamped, from their headers.

   ------------
   -- Better --
   ------------

   function Better
     (Segment  : Natural;
      Than     : Natural;
      Sequence : Word_64)
      return Boolean
   is
      Full : constant Word_64 := Rose.Limits.Segment_Pages - 1;

      function Cost (S : Natural) return Word_64
      is (Full + Word_64 (Mem.Segment_Usage.Live (S)));

      function Gain (S : Natural) return Word_64
      is ((Full - Word_64 (Mem.Segment_Usage.Live (S)))
          * (Sequence - Mem.Segment_Usage.Written (S)));

   begin
      --  (1 - u) * age / (1 + u), with u = live / Full, compared by
      --  multiplying out: mem has no 64-bit division.

      return Than = 0
        or else Gain (Segment) * Cost (Than) > Gain (Than) * Cost (Segment);
   end Better;

   ------------
   -- Choose --
   ------------

   function Choose (Sequence : Word_64) return Natural is
      Best : Natural := 0;
   begin
      for Segment in 1 .. Mem.Segment_Usage.Segment_Count - 1 loop
         declare
            Written : constant Word_64 :=
                        Mem.Segment_Usage.Written (Segment);
         begin
            --  A segment that mem counts as free, or that the open entry
            --  or the last committed one wrote, is never cleaned, nor is
            --  one whose pages are all live: its data stays where it is.

            if Written /= 0
              and then Written < Sequence
              and then Mem.Segment_Usage.Live (Segment)
                < Rose.Limits.Segment_Pages - 1
              and then not Mem.Segment_Usage.Is_Freeing (Segment)
              and then Better (Segment, Best, Sequence)
            then
               Best := Segment;
            end if;
         end;
      end loop;
      return Best;
   end Choose;

   -----------
   -- Clean --
   -----------

   procedure Clean is
      Space   : Mem.Page_Log.Log_Space;
      Low     : Boolean;
      Cleaned : Natural := 0;
      Done    : Boolean;
   begin
      --  The log has committed an entry. If mem's part of it asked for
      --  segments to be freed, they are free now.

      if Asked then
         Mem.Segment_Usage.Commit_Freeing;
         Asked := False;
      end if;

      if not Mem.Page_Log.Is_Available then
         return;
      end if;

      Space := Mem.Page_Log.Space;
      Stamp_Entries (Space);

      if Mem.Segment_Usage.Segment_Count = 0 then
         return;
      end if;

      Low := Space.Free_Segments < Rose.Limits.Log_Reserve_Segments;

      loop
         exit when not Mem.Virtual_Map.Can_Copy;

         if Current = 0 then
            declare
               Gained : constant Word_32 :=
                          (if Cleaned = 0 then Space.Free_Segments
                           else Mem.Page_Log.Free_Segments)
                          + Word_32 (Mem.Segment_Usage.Freeing_Count);
               --  What the log will have free once the segments cleaned
               --  so far are freed.
            begin
               exit when Mem.Segment_Usage.Freeing_Count
                 = Mem.Segment_Usage.Max_Freeing;
               if Low then
                  exit when Gained >= Rose.Limits.Log_Reserve_Segments;
               else
                  exit when Cleaned >= Rose.Limits.Clean_Segment_Limit
                    or else Gained >= Rose.Limits.Clean_Free_Segments;
               end if;
            end;

            Current := Choose (Word_64 (Space.Last_Sequence));
            exit when Current = 0;

            Mem.Page_Log.Read
              (Word_32 (Current) * Rose.Limits.Segment_Pages,
               Summary_Buffer'Address);

            --  The summary says which entry wrote the segment. One without
            --  a summary is counted as free, so that it isn't chosen
            --  again: it is stamped again if an entry uses it. One that
            --  the last committed entry, or the open one, wrote is left.

            if Summary.Magic /= Rose.Checkpoints.Summary_Magic
              or else Summary.Sequence = 0
            then
               Mem.Segment_Usage.Free (Current);
               Current := 0;
            else
               Mem.Segment_Usage.Stamp (Current, Summary.Sequence);
               if Summary.Sequence >= Word_64 (Space.Last_Sequence) then
                  Current := 0;
               else
                  Next_Slot := 1;
               end if;
            end if;
         end if;

         if Current /= 0 then
            Clean_Current (Done);
            exit when not Done;
            Mem.Segment_Usage.Mark_Freeing (Current);
            Current := 0;
            Cleaned := Cleaned + 1;
         end if;
      end loop;
   end Clean;

   -------------------
   -- Clean_Current --
   -------------------

   procedure Clean_Current (Done : out Boolean) is
      Base  : constant Word_32 :=
                Word_32 (Current) * Rose.Limits.Segment_Pages;
      Batch : Mem.Virtual_Map.Copied_Pages
        (1 .. Rose.Limits.Page_Out_Batch_Pages);
      Count : Natural := 0;
      First : Positive := Next_Slot;
      --  The slot of the first page in Batch.
      Slot  : Positive := Next_Slot;

      function Flush return Boolean;
      --  Copy the pages of Batch forward. True if they were, or if there
      --  were none, and then the slots before Slot are done; otherwise
      --  the next round starts again from Batch's first.

      -----------
      -- Flush --
      -----------

      function Flush return Boolean is
         Success : Boolean;
      begin
         if Count > 0 then
            Mem.Virtual_Map.Copy_Forward (Batch (1 .. Count), Success);
            if not Success then
               Next_Slot := First;
               return False;
            end if;
            Count := 0;
         end if;
         Next_Slot := Slot;
         return True;
      end Flush;

   begin
      Done := False;

      while Slot <= Rose.Checkpoints.Summary_Tags loop
         declare
            Tag      : constant Rose.Checkpoints.Log_Tag :=
                         Summary.Tags (Word_32 (Slot));
            Log_Page : constant Word_32 := Base + Word_32 (Slot);
         begin
            if Tag.Owner <= Word_32 (Process_Id'Last) then
               if Tag.Kind = Rose.Checkpoints.Tag_Process_Page
                 and then Tag.Item
                   <= Word_64 (Rose.Addresses.Virtual_Page_Address'Last)
                 and then Mem.Log_Index.Find
                   (Process_Id (Tag.Owner),
                    Rose.Addresses.Virtual_Page_Address (Tag.Item))
                 = Log_Page
               then
                  if Count = 0 then
                     First := Slot;
                  end if;
                  Count := Count + 1;
                  Batch (Count) :=
                    (Process  => Process_Id (Tag.Owner),
                     Page     =>
                       Rose.Addresses.Virtual_Page_Address (Tag.Item),
                     Log_Page => Log_Page);
               elsif Tag.Kind = Rose.Checkpoints.Tag_Index_Page
                 and then Tag.Item <= Word_64 (Word_16'Last)
                 and then Mem.Log_Index.Is_Live_Index_Page
                   (Process_Id (Tag.Owner), Word_16 (Tag.Item), Log_Page)
               then
                  declare
                     Success : Boolean;
                  begin
                     Mem.Log_Index.Rewrite
                       (Process_Id (Tag.Owner), Word_16 (Tag.Item),
                        Success);

                     --  Too many index pages wait to be written again:
                     --  this one is tried again after the checkpoint.

                     if not Success then
                        if Flush then
                           Next_Slot := Slot;
                        end if;
                        return;
                     end if;
                  end;
               end if;
            end if;
         end;

         Slot := Slot + 1;

         if Count = Batch'Last then
            if not Flush or else not Mem.Virtual_Map.Can_Copy then
               return;
            end if;
         end if;
      end loop;

      Done := Flush;
   end Clean_Current;

   ------------------
   -- Free_Cleaned --
   ------------------

   procedure Free_Cleaned is
   begin
      for Index in 1 .. Mem.Segment_Usage.Freeing_Count loop
         Mem.Page_Log.Free_Segment
           (Word_32 (Mem.Segment_Usage.Freeing_Segment (Index)));
      end loop;
      Asked := Mem.Segment_Usage.Freeing_Count > 0;
   end Free_Cleaned;

   ----------------
   -- Load_Usage --
   ----------------

   procedure Load_Usage is
      Space         : constant Mem.Page_Log.Log_Space :=
                        Mem.Page_Log.Space;
      Found         : Natural := 0;
      Process_Count : Natural := 0;
      Usage_Pages   : Natural := 0;
   begin
      if Space.Last_Entry = 0 then
         return;
      end if;

      Mem.Page_Log.Read (Space.Last_Entry, Header_Buffer'Address);
      if Header.Magic /= Rose.Checkpoints.Log_Entry_Magic
        or else Header.Sequence /= Word_64 (Space.Last_Sequence)
      then
         return;
      end if;

      --  mem's tables are the pages tagged as its tables, in the order
      --  of the entry's pages: the header, the process records, then the
      --  table of segment usage. If the log has fewer segments than the
      --  table, as when a test makes it smaller, the rest are left out
      --  (Mem.Segment_Usage.Restore_Page).

      for Index in 1 .. Natural (Header.Segment_Count) loop
         exit when Index > Rose.Checkpoints.Max_Entry_Segments;
         declare
            Value   : constant Word_32 := Header.Segments (Index);
            Base    : constant Word_32 :=
                        Value / Rose.Limits.Segment_Pages
                        * Rose.Limits.Segment_Pages;
            Count   : constant Word_32 :=
                        Value mod Rose.Limits.Segment_Pages;
         begin
            Mem.Page_Log.Read (Base, Summary_Buffer'Address);
            if Summary.Magic /= Rose.Checkpoints.Summary_Magic then
               return;
            end if;

            for Slot in 1 .. Count loop
               declare
                  Tag : constant Rose.Checkpoints.Log_Tag :=
                          Summary.Tags (Slot);
               begin
                  if Tag.Kind = Rose.Checkpoints.Tag_Tables
                    and then Tag.Owner = Rose.Checkpoints.Tables_Of_Mem
                  then
                     Found := Found + 1;
                     if Found = 1 then
                        Mem.Page_Log.Read
                          (Base + Slot, Table_Buffer'Address);
                        if Table_Header.Magic
                          /= Rose.Checkpoints.Mem_Table_Magic
                          or else Table_Header.Version
                            /= Rose.Checkpoints.Mem_Table_Version
                        then
                           return;
                        end if;
                        Process_Count :=
                          Natural (Table_Header.Process_Count);
                        Usage_Pages := Natural (Table_Header.Usage_Pages);
                        Mem.Segment_Usage.Set_Stamped
                          (Table_Header.Stamped);
                     elsif Found > 1 + Process_Count then
                        Mem.Page_Log.Read
                          (Base + Slot, Table_Buffer'Address);
                        Mem.Segment_Usage.Restore_Page
                          (Found - 1 - Process_Count,
                           Table_Buffer'Address);
                        if Found = 1 + Process_Count + Usage_Pages then
                           return;
                        end if;
                     end if;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Load_Usage;

   ------------------------
   -- Prepare_Checkpoint --
   ------------------------

   procedure Prepare_Checkpoint is
   begin
      Asked := False;
      if Mem.Segment_Usage.Freeing_Count > 0 then
         Mem.Shared_Pages.Unsave_Modified;
      end if;
   end Prepare_Checkpoint;

   -------------------
   -- Stamp_Entries --
   -------------------

   procedure Stamp_Entries (Space : Mem.Page_Log.Log_Space) is
      Location : Word_32 := Space.Last_Entry;
      Sequence : Word_64 := Word_64 (Space.Last_Sequence);
      Steps    : Natural := 0;
   begin
      if Sequence <= Mem.Segment_Usage.Stamped then
         return;
      end if;

      while Location /= 0
        and then Sequence > Mem.Segment_Usage.Stamped
        and then Steps < Max_Stamp_Steps
      loop
         Mem.Page_Log.Read (Location, Header_Buffer'Address);
         exit when Header.Magic /= Rose.Checkpoints.Log_Entry_Magic
           or else Header.Sequence /= Sequence;

         for Index in 1 .. Natural (Header.Segment_Count) loop
            exit when Index > Rose.Checkpoints.Max_Entry_Segments;
            Mem.Segment_Usage.Stamp
              (Natural (Header.Segments (Index)
                        / Rose.Limits.Segment_Pages),
               Sequence);
         end loop;

         Location := Word_32 (Header.Previous);
         Sequence := Sequence - 1;
         Steps := Steps + 1;
      end loop;

      Mem.Segment_Usage.Set_Stamped (Word_64 (Space.Last_Sequence));
   end Stamp_Entries;

end Mem.Cleaning;
