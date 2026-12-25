with System.Storage_Elements;

with Rose.Addresses;
with Rose.Checkpoints;
with Rose.Limits;
with Rose.Words;

with Mem.Log_Index;
with Mem.Page_Table;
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

   Map_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   Map        : Rose.Checkpoints.Table_Map_Page
     with Import, Address => Map_Buffer'Address;
   --  A page of the last entry's table map, read by Load_Usage and
   --  Load_Mapped.

   Max_Mapped_Segments : constant := 256;

   type Mapped_Segment is
      record
         Segment : Natural;
         Count   : Natural;
      end record;

   Mapped_Segments : array (1 .. Max_Mapped_Segments) of Mapped_Segment;
   Mapped_Last     : Natural := 0;
   Mapped_Sequence : Word_64 := 0;
   --  How many table pages the last committed entry's table map names in
   --  each segment it names any in, in order of segment, and that entry's
   --  sequence number (ADR 0064, section 10). The usage table doesn't
   --  count them, but cleaning has to: a segment of mapped table pages
   --  isn't empty, and the log copies them when it frees the segment, so
   --  cleaning it would give back nothing. If the map names pages in
   --  more than Max_Mapped_Segments segments, the rest aren't counted.

   Current   : Natural := 0;
   Next_Slot : Positive := 1;
   --  The segment being cleaned, or 0, and the first of its pages that
   --  hasn't been dealt with. A round that stops in a segment carries on
   --  from there in the next round.

   Asked          : Boolean := False;
   Asked_Sequence : Word_32 := 0;
   --  mem has asked the log to free the segments marked freeing in its
   --  part of the entry that commits as Asked_Sequence. They are free
   --  once the log's last committed entry is that one or later. The log
   --  tells mem of a commit with a send that doesn't wait, which is lost
   --  if mem isn't receiving then, so mem goes by the log's sequence, not
   --  by the message: asking again for a segment that the log had freed
   --  and used again would free a segment of live pages (#2122).

   procedure Note_Commits (Space : Mem.Page_Log.Log_Space);
   --  If the log has committed the entry in which mem last asked for the
   --  marked segments to be freed, count them as free.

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

   function Entry_Page (Number : Positive) return Word_32;
   --  The log page of page Number of the pages in the segments of the
   --  entry whose header is in Header, or 0.

   procedure Load_Mapped (Space : Mem.Page_Log.Log_Space);
   --  Count the table pages that the last committed entry's map names, by
   --  segment, unless they are counted already.

   function Mapped (Segment : Natural) return Natural;
   --  The table pages that the last committed entry's map names in
   --  Segment.

   function Used (Segment : Natural) return Natural;
   --  The live pages of Segment and the mapped table pages in it, up to
   --  a segment's pages.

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
      is (Full + Word_64 (Used (S)));

      function Gain (S : Natural) return Word_64
      is ((Full - Word_64 (Used (S)))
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
            --  one whose pages are all live or mapped tables: its data
            --  stays where it is.

            if Written /= 0
              and then Written < Sequence
              and then Used (Segment) < Rose.Limits.Segment_Pages - 1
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
      if not Mem.Page_Log.Is_Available then
         return;
      end if;

      --  The log has committed an entry. If mem's part of it asked for
      --  segments to be freed, they are free now.

      Space := Mem.Page_Log.Space;
      Note_Commits (Space);
      Stamp_Entries (Space);
      Load_Mapped (Space);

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
                  exit when Gained >= Rose.Limits.Clean_Free_Segments;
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

      --  After the copies, which take free segments too.

      Follow_Log_Space (Mem.Page_Log.Space);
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

   ----------------
   -- Entry_Page --
   ----------------

   function Entry_Page (Number : Positive) return Word_32 is
      Before : Natural := 0;
   begin
      for Index in 1 .. Natural (Header.Segment_Count) loop
         exit when Index > Rose.Checkpoints.Max_Entry_Segments;
         declare
            Value : constant Word_32 := Header.Segments (Index);
            Count : constant Natural :=
                      Natural (Value mod Rose.Limits.Segment_Pages);
         begin
            if Number <= Before + Count then
               return Value / Rose.Limits.Segment_Pages
                 * Rose.Limits.Segment_Pages
                 + Word_32 (Number - Before);
            end if;
            Before := Before + Count;
         end;
      end loop;
      return 0;
   end Entry_Page;

   ----------------------
   -- Follow_Log_Space --
   ----------------------

   procedure Follow_Log_Space (Space : Mem.Page_Log.Log_Space) is
      Free     : constant Natural := Natural (Space.Free_Segments);
      Kept     : constant Natural :=
                   Rose.Limits.Checkpoint_Written_Pages
                   + Rose.Limits.Handover_Written_Pages
                   + Rose.Limits.Log_Table_Margin;
      Overhead : constant Natural :=
                   Rose.Limits.Clean_Margin_Segments + 1
                   + Rose.Limits.Log_Commit_Segments;
      Room     : Natural := 0;
   begin
      if Space.Segment_Count = 0 then
         return;
      end if;

      if Free >= Rose.Limits.Log_Reserve_Segments then
         Mem.Page_Table.Set_Dirty_Limit (Rose.Limits.Max_Dirty_Pages);
         return;
      end if;

      if Free > Overhead
        and then (Free - Overhead) * (Rose.Limits.Segment_Pages - 1) > Kept
      then
         Room := (Free - Overhead) * (Rose.Limits.Segment_Pages - 1) - Kept;
      end if;

      Mem.Page_Table.Set_Dirty_Limit (Room);
   end Follow_Log_Space;

   ------------------
   -- Free_Cleaned --
   ------------------

   procedure Free_Cleaned is
      Space : constant Mem.Page_Log.Log_Space := Mem.Page_Log.Space;
   begin
      Note_Commits (Space);
      for Index in 1 .. Mem.Segment_Usage.Freeing_Count loop
         Mem.Page_Log.Free_Segment
           (Word_32 (Mem.Segment_Usage.Freeing_Segment (Index)));
      end loop;
      Asked := Mem.Segment_Usage.Freeing_Count > 0;
      Asked_Sequence := Space.Last_Sequence + 1;
   end Free_Cleaned;

   -----------------
   -- Load_Mapped --
   -----------------

   procedure Load_Mapped (Space : Mem.Page_Log.Log_Space) is
      Per_Page : constant := Rose.Checkpoints.Map_Entries_Per_Page;
      Count    : Natural;
      Pages    : Natural;
      Physical : Natural := 0;

      procedure Add_Mapped (Segment : Natural);

      ----------------
      -- Add_Mapped --
      ----------------

      procedure Add_Mapped (Segment : Natural) is
         Low  : Natural := 0;
         High : Natural := Mapped_Last;
         --  The segments up to Low are before Segment, and those after
         --  High are Segment or after it.
      begin
         while Low < High loop
            declare
               Middle : constant Positive := (Low + High + 1) / 2;
            begin
               if Mapped_Segments (Middle).Segment < Segment then
                  Low := Middle;
               else
                  High := Middle - 1;
               end if;
            end;
         end loop;

         if Low < Mapped_Last
           and then Mapped_Segments (Low + 1).Segment = Segment
         then
            Mapped_Segments (Low + 1).Count :=
              Mapped_Segments (Low + 1).Count + 1;
         elsif Mapped_Last < Max_Mapped_Segments then
            for Index in reverse Low + 1 .. Mapped_Last loop
               Mapped_Segments (Index + 1) := Mapped_Segments (Index);
            end loop;
            Mapped_Segments (Low + 1) := (Segment => Segment, Count => 1);
            Mapped_Last := Mapped_Last + 1;
         end if;
      end Add_Mapped;

   begin
      if Space.Last_Entry = 0
        or else Word_64 (Space.Last_Sequence) = Mapped_Sequence
      then
         return;
      end if;

      Mapped_Last := 0;
      Mapped_Sequence := Word_64 (Space.Last_Sequence);

      Mem.Page_Log.Read (Space.Last_Entry, Header_Buffer'Address);
      if Header.Magic /= Rose.Checkpoints.Log_Entry_Magic
        or else Header.Sequence /= Mapped_Sequence
      then
         return;
      end if;

      --  The map's pages are the last of the pages in the entry's
      --  segments.

      Count := Natural (Header.Map_Count);
      Pages := (Count + Per_Page - 1) / Per_Page;
      for Index in 1 .. Natural (Header.Segment_Count) loop
         exit when Index > Rose.Checkpoints.Max_Entry_Segments;
         Physical := Physical
           + Natural (Header.Segments (Index) mod Rose.Limits.Segment_Pages);
      end loop;
      if Pages > Physical then
         return;
      end if;

      for Page in 1 .. Pages loop
         Mem.Page_Log.Read
           (Entry_Page (Physical - Pages + Page), Map_Buffer'Address);
         exit when Map.Magic /= Rose.Checkpoints.Table_Map_Magic
           or else Map.Sequence /= Header.Sequence
           or else Map.Count > Per_Page;
         for Index in 1 .. Natural (Map.Count) loop
            Add_Mapped
              (Natural (Map.Entries (Index).Location
                        / Rose.Limits.Segment_Pages));
         end loop;
      end loop;
   end Load_Mapped;

   ----------------
   -- Load_Usage --
   ----------------

   procedure Load_Usage is
      Per_Page      : constant := Rose.Checkpoints.Map_Entries_Per_Page;
      No_Owner      : constant Word_32 := Word_32'Last;
      Space         : constant Mem.Page_Log.Log_Space :=
                        Mem.Page_Log.Space;
      Found         : Natural := 0;
      Process_Count : Natural := 0;
      Usage_Pages   : Natural := 0;
      Map_Count     : Natural := 0;
      Map_Pages     : Natural := 0;
      Physical      : Natural := 0;
      Data_Pages    : Natural := 0;
      Ordinal       : Natural := 0;
      Next_Mapped   : Positive := 1;
      Loaded_Page   : Natural := 0;
      Index         : Positive := 1;
      Done          : Boolean := False;

      procedure Take
        (Owner    : Word_32;
         Log_Page : Word_32);
      --  The entry's page Index is Log_Page, which is a page of Owner's
      --  tables, or not a table page if Owner is No_Owner.

      procedure Take_Mapped;
      --  Take the pages that the map names, from Index on, up to one it
      --  doesn't name.

      ----------
      -- Take --
      ----------

      procedure Take
        (Owner    : Word_32;
         Log_Page : Word_32)
      is
      begin
         Index := Index + 1;
         if Done or else Owner /= Rose.Checkpoints.Tables_Of_Mem then
            return;
         end if;

         Found := Found + 1;
         if Found = 1 then
            Mem.Page_Log.Read (Log_Page, Table_Buffer'Address);
            if Table_Header.Magic /= Rose.Checkpoints.Mem_Table_Magic
              or else Table_Header.Version
                /= Rose.Checkpoints.Mem_Table_Version
            then
               Done := True;
               return;
            end if;
            Process_Count := Natural (Table_Header.Process_Count);
            Usage_Pages := Natural (Table_Header.Usage_Pages);
            Mem.Segment_Usage.Set_Stamped (Table_Header.Stamped);
         elsif Found > 1 + Process_Count then
            Mem.Page_Log.Read (Log_Page, Table_Buffer'Address);
            Mem.Segment_Usage.Restore_Page
              (Found - 1 - Process_Count, Table_Buffer'Address);
            if Found = 1 + Process_Count + Usage_Pages then
               Done := True;
            end if;
         end if;
      end Take;

      -----------------
      -- Take_Mapped --
      -----------------

      procedure Take_Mapped is
      begin
         while not Done and then Next_Mapped <= Map_Count loop
            declare
               Page : constant Positive := (Next_Mapped - 1) / Per_Page + 1;
               Slot : constant Positive :=
                        Next_Mapped - (Page - 1) * Per_Page;
            begin
               if Page /= Loaded_Page then
                  Mem.Page_Log.Read
                    (Entry_Page (Physical - Map_Pages + Page),
                     Map_Buffer'Address);
                  if Map.Magic /= Rose.Checkpoints.Table_Map_Magic
                    or else Map.Sequence /= Header.Sequence
                  then
                     Done := True;
                     return;
                  end if;
                  Loaded_Page := Page;
               end if;

               exit when Natural (Map.Entries (Slot).Index
                                  and Rose.Checkpoints.Map_Index_Mask)
                 /= Index;

               Next_Mapped := Next_Mapped + 1;
               Take (Map.Entries (Slot).Index
                       / 2 ** Rose.Checkpoints.Map_Index_Bits,
                     Map.Entries (Slot).Location);
            end;
         end loop;
      end Take_Mapped;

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

      --  mem's tables are the entry's pages tagged as its tables, in
      --  order: the header, the process records, then the table of
      --  segment usage. Those that the entry's table map names are in
      --  earlier entries (ADR 0064, section 10). If the log has fewer
      --  segments than the table, as when a test makes it smaller, the
      --  rest are left out (Mem.Segment_Usage.Restore_Page).

      Map_Count := Natural (Header.Map_Count);
      Map_Pages := (Map_Count + Per_Page - 1) / Per_Page;
      for Index in 1 .. Natural (Header.Segment_Count) loop
         exit when Index > Rose.Checkpoints.Max_Entry_Segments;
         Physical := Physical
           + Natural (Header.Segments (Index) mod Rose.Limits.Segment_Pages);
      end loop;

      if Map_Count > Natural (Header.Page_Count)
        or else Map_Pages > Physical
      then
         return;
      end if;
      Data_Pages := Natural (Header.Page_Count) - Map_Count;

      for Segment_Index in 1 .. Natural (Header.Segment_Count) loop
         exit when Done
           or else Segment_Index > Rose.Checkpoints.Max_Entry_Segments
           or else Ordinal >= Data_Pages;
         declare
            Value   : constant Word_32 := Header.Segments (Segment_Index);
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
               exit when Done or else Ordinal >= Data_Pages;
               Take_Mapped;
               exit when Done;
               Ordinal := Ordinal + 1;
               declare
                  Tag : constant Rose.Checkpoints.Log_Tag :=
                          Summary.Tags (Slot);
               begin
                  Take ((if Tag.Kind = Rose.Checkpoints.Tag_Tables
                         then Tag.Owner else No_Owner),
                        Base + Slot);
               end;
            end loop;
         end;
      end loop;

      Take_Mapped;
      Follow_Log_Space (Space);
   end Load_Usage;

   ------------
   -- Mapped --
   ------------

   function Mapped (Segment : Natural) return Natural is
      Low  : Natural := 1;
      High : Natural := Mapped_Last;
   begin
      while Low <= High loop
         declare
            Middle    : constant Positive := (Low + High) / 2;
            At_Middle : constant Natural :=
                          Mapped_Segments (Middle).Segment;
         begin
            if At_Middle = Segment then
               return Mapped_Segments (Middle).Count;
            elsif At_Middle < Segment then
               Low := Middle + 1;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;
      return 0;
   end Mapped;

   ------------------
   -- Note_Commits --
   ------------------

   procedure Note_Commits (Space : Mem.Page_Log.Log_Space) is
   begin
      if Asked and then Space.Last_Sequence >= Asked_Sequence then
         Mem.Segment_Usage.Commit_Freeing;
         Asked := False;
      end if;
   end Note_Commits;

   ------------------------
   -- Prepare_Checkpoint --
   ------------------------

   procedure Prepare_Checkpoint is
   begin
      if Asked then
         Note_Commits (Mem.Page_Log.Space);
      end if;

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

   ----------
   -- Used --
   ----------

   function Used (Segment : Natural) return Natural is
   begin
      return Natural'Min
        (Mem.Segment_Usage.Live (Segment) + Mapped (Segment),
         Rose.Limits.Segment_Pages - 1);
   end Used;

end Mem.Cleaning;
