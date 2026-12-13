with Rose.Checkpoints;
with Rose.Limits;

with Mem.Own_Pages;

package body Mem.Segment_Usage is

   use Rose.Words;

   Max_Segments : constant := 32 * 1024;
   --  More than a root's bitmap can say are free (Log.Header).

   subtype Segment_Index is Natural range 0 .. Max_Segments - 1;

   type Usage_Array is
     array (Segment_Index) of Rose.Checkpoints.Segment_Usage
     with Component_Size => 32;

   type Pending_Array is array (Segment_Index) of Word_16
     with Component_Size => 16;

   Usage_Base   : constant := 16#1420_0000#;
   Pending_Base : constant := 16#1424_0000#;
   --  128 KB and 64 KB, after the index's directories (Mem.Log_Index),
   --  which end at 16#1414_0000#. Pages are mapped for the segments the
   --  log has (Start).

   Usage   : Usage_Array
     with Import, Address => System'To_Address (Usage_Base);
   Pending : Pending_Array
     with Import, Address => System'To_Address (Pending_Base);
   --  The copies of each segment that the checkpoint being written makes
   --  dead (Remove_At_Commit).

   Usage_Table   : Mem.Own_Pages.Own_Table :=
                     (Base   => System'To_Address (Usage_Base),
                      Mapped => 0);
   Pending_Table : Mem.Own_Pages.Own_Table :=
                     (Base   => System'To_Address (Pending_Base),
                      Mapped => 0);

   Count : Natural := 0;
   --  Usage and Pending have pages for segments 0 .. Count - 1.

   Has_Pending : Boolean := False;

   Last_Stamped : Word_64 := 0;

   Freeing      : array (1 .. Max_Freeing) of Natural := (others => 0);
   Freeing_Last : Natural := 0;

   --------------
   -- Add_Page --
   --------------

   procedure Add_Page (Log_Page : Rose.Words.Word_32) is
      Segment : constant Natural := Segment_Of (Log_Page);
   begin
      if Segment in 1 .. Count - 1
        and then Usage (Segment).Live < Word_8'Last
      then
         Usage (Segment).Live := Usage (Segment).Live + 1;
      end if;
   end Add_Page;

   --------------------
   -- Commit_Freeing --
   --------------------

   procedure Commit_Freeing is
   begin
      for Segment of Freeing (1 .. Freeing_Last) loop
         Free (Segment);
      end loop;
      Freeing_Last := 0;
   end Commit_Freeing;

   --------------------
   -- End_Checkpoint --
   --------------------

   procedure End_Checkpoint (Committed : Boolean) is
   begin
      if not Has_Pending then
         return;
      end if;

      for Segment in 1 .. Count - 1 loop
         if Pending (Segment) /= 0 then
            if Committed then
               Usage (Segment).Live :=
                 (if Word_16 (Usage (Segment).Live) > Pending (Segment)
                  then Usage (Segment).Live - Word_8 (Pending (Segment))
                  else 0);
            end if;
            Pending (Segment) := 0;
         end if;
      end loop;
      Has_Pending := False;
   end End_Checkpoint;

   ----------
   -- Free --
   ----------

   procedure Free (Segment : Natural) is
   begin
      if Segment in 1 .. Count - 1 then
         Usage (Segment) := (Live => 0, Written => 0);
         Pending (Segment) := 0;
      end if;
   end Free;

   -------------------
   -- Freeing_Count --
   -------------------

   function Freeing_Count return Natural is
   begin
      return Freeing_Last;
   end Freeing_Count;

   ---------------------
   -- Freeing_Segment --
   ---------------------

   function Freeing_Segment (Index : Positive) return Natural is
   begin
      return Freeing (Index);
   end Freeing_Segment;

   ----------------
   -- Is_Freeing --
   ----------------

   function Is_Freeing (Segment : Natural) return Boolean is
   begin
      for Item of Freeing (1 .. Freeing_Last) loop
         if Item = Segment then
            return True;
         end if;
      end loop;
      return False;
   end Is_Freeing;

   ----------
   -- Live --
   ----------

   function Live (Segment : Natural) return Natural is
   begin
      return (if Segment < Count then Natural (Usage (Segment).Live)
              else 0);
   end Live;

   ------------------
   -- Mark_Freeing --
   ------------------

   procedure Mark_Freeing (Segment : Natural) is
   begin
      if Freeing_Last < Max_Freeing and then not Is_Freeing (Segment) then
         Freeing_Last := Freeing_Last + 1;
         Freeing (Freeing_Last) := Segment;
      end if;
   end Mark_Freeing;

   ----------------
   -- Page_Count --
   ----------------

   function Page_Count return Natural is
   begin
      return (Count + Rose.Checkpoints.Usage_Per_Page - 1)
        / Rose.Checkpoints.Usage_Per_Page;
   end Page_Count;

   ----------------------
   -- Remove_At_Commit --
   ----------------------

   procedure Remove_At_Commit (Log_Page : Rose.Words.Word_32) is
      Segment : constant Natural := Segment_Of (Log_Page);
   begin
      if Segment in 1 .. Count - 1
        and then Pending (Segment) < Word_16'Last
      then
         Pending (Segment) := Pending (Segment) + 1;
         Has_Pending := True;
      end if;
   end Remove_At_Commit;

   -----------------
   -- Remove_Page --
   -----------------

   procedure Remove_Page (Log_Page : Rose.Words.Word_32) is
      Segment : constant Natural := Segment_Of (Log_Page);
   begin
      if Segment in 1 .. Count - 1
        and then Usage (Segment).Live > 0
      then
         Usage (Segment).Live := Usage (Segment).Live - 1;
      end if;
   end Remove_Page;

   ------------------
   -- Restore_Page --
   ------------------

   procedure Restore_Page
     (Index : Positive;
      Page  : System.Address)
   is
      Source : Rose.Checkpoints.Segment_Usage_Page
        with Import, Address => Page;
      First  : constant Natural :=
                 (Index - 1) * Rose.Checkpoints.Usage_Per_Page;
   begin
      for I in Source'Range loop
         exit when First + I - 1 >= Count;
         Usage (First + I - 1) := Source (I);
      end loop;
   end Restore_Page;

   ---------------
   -- Save_Page --
   ---------------

   procedure Save_Page
     (Index : Positive;
      Page  : System.Address)
   is
      Target : Rose.Checkpoints.Segment_Usage_Page
        with Import, Address => Page;
      First  : constant Natural :=
                 (Index - 1) * Rose.Checkpoints.Usage_Per_Page;
   begin
      for I in Target'Range loop
         declare
            Segment : constant Natural := First + I - 1;
         begin
            if Segment >= Count or else Segment = 0
              or else Is_Freeing (Segment)
            then
               Target (I) := (Live => 0, Written => 0);
            else
               Target (I) := Usage (Segment);
               Target (I).Live :=
                 (if Word_16 (Usage (Segment).Live) > Pending (Segment)
                  then Usage (Segment).Live - Word_8 (Pending (Segment))
                  else 0);
            end if;
         end;
      end loop;
   end Save_Page;

   -------------------
   -- Segment_Count --
   -------------------

   function Segment_Count return Natural is
   begin
      return Count;
   end Segment_Count;

   ----------------
   -- Segment_Of --
   ----------------

   function Segment_Of (Log_Page : Rose.Words.Word_32) return Natural is
   begin
      return Natural (Log_Page / Rose.Limits.Segment_Pages);
   end Segment_Of;

   -----------------
   -- Set_Stamped --
   -----------------

   procedure Set_Stamped (Sequence : Rose.Words.Word_64) is
   begin
      Last_Stamped := Sequence;
   end Set_Stamped;

   -----------
   -- Stamp --
   -----------

   procedure Stamp
     (Segment  : Natural;
      Sequence : Rose.Words.Word_64)
   is
   begin
      if Segment in 1 .. Count - 1 then
         Usage (Segment).Written :=
           (if Sequence > Word_64 (Rose.Checkpoints.Written_Sequence'Last)
            then Rose.Checkpoints.Written_Sequence'Last
            else Rose.Checkpoints.Written_Sequence (Sequence));
      end if;
   end Stamp;

   -------------
   -- Stamped --
   -------------

   function Stamped return Rose.Words.Word_64 is
   begin
      return Last_Stamped;
   end Stamped;

   -----------
   -- Start --
   -----------

   procedure Start
     (Segment_Count : Rose.Words.Word_32;
      Success       : out Boolean)
   is
   begin
      Success := True;
      if Natural (Segment_Count) <= Count then
         return;
      end if;

      if Segment_Count > Max_Segments then
         Success := False;
         return;
      end if;

      Mem.Own_Pages.Extend
        (Usage_Table, Natural (Segment_Count) * 4, Success);
      if Success then
         Mem.Own_Pages.Extend
           (Pending_Table, Natural (Segment_Count) * 2, Success);
      end if;

      --  The new pages are zeros: the segments are free.

      if Success then
         Count := Natural (Segment_Count);
      end if;
   end Start;

   -------------
   -- Written --
   -------------

   function Written (Segment : Natural) return Rose.Words.Word_64 is
   begin
      return (if Segment < Count then Word_64 (Usage (Segment).Written)
              else 0);
   end Written;

end Mem.Segment_Usage;
