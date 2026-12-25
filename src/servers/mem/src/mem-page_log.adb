with System.Storage_Elements;

with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls;

with Rose.Interfaces.Checkpoints.Page_Log.Client;

with Mem.Cleaning;
with Mem.Segment_Usage;

package body Mem.Page_Log is

   use type Rose.Capabilities.Capability;
   use type Rose.Checkpoints.Log_Tag_Kind;
   use type Rose.Words.Word_32;

   Page_Log_Cap  : Rose.Capabilities.Capability := 0;
   Client        : Rose.Interfaces.Checkpoints.Page_Log.Client.Page_Log_Client;
   Client_Open   : Boolean := False;
   Usage_Started : Boolean := False;

   procedure Open_Client;
   --  Open the client, if init has given mem the cap and it isn't open.

   ---------
   -- Add --
   ---------

   procedure Add
     (Map      : in out Batch_Map;
      Log_Page : Rose.Words.Word_32;
      Success  : out Boolean)
   is
   begin
      Success := True;

      if Map.Last > 0 then
         declare
            Run : Batch_Run renames Map.Runs (Map.Last);
         begin
            if Log_Page = Run.Log_Page + (Map.Count - Run.First_Index) then
               Map.Count := Map.Count + 1;
               return;
            end if;
         end;
      end if;

      if Map.Last = Max_Batch_Runs then
         Success := False;
         return;
      end if;

      Map.Last := Map.Last + 1;
      Map.Runs (Map.Last) :=
        (First_Index => Map.Count, Log_Page => Log_Page);
      Map.Count := Map.Count + 1;
   end Add;

   ------------
   -- Append --
   ------------

   function Append
     (Page : System.Address;
      Tag  : Rose.Checkpoints.Log_Tag)
      return Rose.Words.Word_32
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send
        (Params,
         Rose.Interfaces.Checkpoints.Page_Log.Client.Get_Append_Page_Cap
           (Client));
      Rose.System_Calls.Send_Buffer (Params, Rose.Limits.Page_Size,
                                     Page, False);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Tag.Kind));
      Rose.System_Calls.Send_Word (Params, Tag.Owner);
      Rose.System_Calls.Send_Word (Params, Tag.Item);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         return 0;
      end if;

      declare
         Log_Page : constant Rose.Words.Word_32 :=
                      Rose.Words.Word_32 (Params.Data (0));
      begin
         if Log_Page /= 0
           and then (Tag.Kind = Rose.Checkpoints.Tag_Process_Page
                     or else Tag.Kind = Rose.Checkpoints.Tag_Index_Page)
         then
            Mem.Segment_Usage.Add_Page (Log_Page);
         end if;
         return Log_Page;
      end;
   end Append;

   ------------------
   -- Append_Batch --
   ------------------

   procedure Append_Batch
     (Pages : System.Address;
      Count : Positive;
      First : out Rose.Words.Word_32)
   is
      use System.Storage_Elements;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send
        (Params,
         Rose.Interfaces.Checkpoints.Page_Log.Client.Get_Append_Batch_Cap
           (Client));
      Rose.System_Calls.Send_Buffer
        (Params, Storage_Count (Count) * Rose.Limits.Page_Size,
         Pages, False);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         First := 0;
      else
         First := Rose.Words.Word_32 (Params.Data (0));
      end if;

      --  The pages after the listing are process pages, from First on.

      if First /= 0 then
         for Index in 0 .. Count - 2 loop
            Mem.Segment_Usage.Add_Page (First + Rose.Words.Word_32 (Index));
         end loop;
      end if;
   end Append_Batch;

   -----------
   -- Clear --
   -----------

   procedure Clear (Map : in out Batch_Map) is
   begin
      Map.Count := 0;
      Map.Last := 0;
   end Clear;

   -------------------
   -- Discard_Pages --
   -------------------

   procedure Discard_Pages (From : Rose.Words.Word_32) is
   begin
      Rose.Interfaces.Checkpoints.Page_Log.Client.Discard_Pages
        (Client, Rose.Words.Word (From));
   end Discard_Pages;

   ---------------------
   -- Fail_Checkpoint --
   ---------------------

   procedure Fail_Checkpoint is
   begin
      Rose.Interfaces.Checkpoints.Page_Log.Client.Fail_Checkpoint (Client);
   end Fail_Checkpoint;

   ------------------
   -- Free_Segment --
   ------------------

   procedure Free_Segment (Segment : Rose.Words.Word_32) is
   begin
      Rose.Interfaces.Checkpoints.Page_Log.Client.Free_Segment
        (Client, Rose.Words.Word (Segment));
   end Free_Segment;

   -------------------
   -- Free_Segments --
   -------------------

   function Free_Segments return Rose.Words.Word_32 is
   begin
      return Space.Free_Segments;
   end Free_Segments;

   ------------------
   -- Is_Available --
   ------------------

   function Is_Available return Boolean is
   begin
      Open_Client;
      if Client_Open and then not Usage_Started then
         Usage_Started := True;

         --  The table of segment usage counts each page appended from
         --  here on.

         declare
            Success : Boolean;
         begin
            Mem.Segment_Usage.Start (Space.Segment_Count, Success);

            --  Without the table, cleaning chooses no segment.

            if Success then
               Mem.Cleaning.Load_Usage;
            end if;
         end;
      end if;
      return Client_Open;
   end Is_Available;

   -----------------
   -- Log_Page_Of --
   -----------------

   function Log_Page_Of
     (Map   : Batch_Map;
      Index : Rose.Words.Word_32)
      return Rose.Words.Word_32
   is
   begin
      if Index >= Map.Count then
         return 0;
      end if;

      for J in reverse 1 .. Map.Last loop
         if Map.Runs (J).First_Index <= Index then
            return Map.Runs (J).Log_Page + (Index - Map.Runs (J).First_Index);
         end if;
      end loop;

      return 0;
   end Log_Page_Of;

   -----------------
   -- Open_Client --
   -----------------

   procedure Open_Client is
   begin
      if not Client_Open and then Page_Log_Cap /= 0 then
         Rose.Interfaces.Checkpoints.Page_Log.Client.Open
           (Client, Page_Log_Cap);
         Client_Open := True;
      end if;
   end Open_Client;

   ----------
   -- Read --
   ----------

   procedure Read
     (Log_Page : Rose.Words.Word_32;
      Page     : System.Address)
   is
      Data : System.Storage_Elements.Storage_Array
        (1 .. Rose.Limits.Page_Size)
        with Import, Address => Page;
   begin
      Rose.Interfaces.Checkpoints.Page_Log.Client.Read_Page
        (Client, Rose.Words.Word (Log_Page), Data);
   end Read;

   -------------
   -- Set_Cap --
   -------------

   procedure Set_Cap (Cap : Rose.Capabilities.Capability) is
   begin
      Page_Log_Cap := Cap;
   end Set_Cap;

   -----------
   -- Space --
   -----------

   function Space return Log_Space is
      Free, Open, Count, Pages, Last, Sequence : Rose.Words.Word;
   begin
      Open_Client;
      if not Client_Open then
         return (others => 0);
      end if;
      Rose.Interfaces.Checkpoints.Page_Log.Client.Get_Space
        (Client, Free, Open, Count, Pages, Last, Sequence);
      return (Free_Segments => Rose.Words.Word_32 (Free),
              Open_Segment  => Rose.Words.Word_32 (Open),
              Segment_Count => Rose.Words.Word_32 (Count),
              Free_Pages    => Rose.Words.Word_32 (Pages),
              Last_Entry    => Rose.Words.Word_32 (Last),
              Last_Sequence => Rose.Words.Word_32 (Sequence));
   end Space;

end Mem.Page_Log;
