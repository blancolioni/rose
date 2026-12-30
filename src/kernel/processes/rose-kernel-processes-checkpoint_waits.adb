with Rose.Boot.Console;
with Rose.Kernel.Processes.Debug;

package body Rose.Kernel.Processes.Checkpoint_Waits is

   use type Rose.Words.Word;

   type Wait_Kind is
     (Ran, Not_Chosen, Fault_Waiting, Fault_With_Mem, Copy_Wait,
      Reply_Wait);
   --  What a watched process was doing at a tick. Fault_Waiting: mem
   --  hasn't taken its fault yet. Fault_With_Mem: mem has it, and holds
   --  it. Copy_Wait: the reserve of copies or the list of written pages
   --  is full.

   type Wait_Counts is array (Wait_Kind) of Natural;

   type Watched_Record is
      record
         Pid           : Process_Id := Null_Process_Id;
         Caller        : Process_Id := Null_Process_Id;
         Counts        : Wait_Counts := (others => 0);
         Since         : Natural := 0;
         Longest       : Natural := 0;
         Fault_Page    : Rose.Addresses.Virtual_Page_Address := 0;
         Fault_Write   : Boolean := False;
         Fault_Execute : Boolean := False;
      end record;
   --  Since: the tick at which an interrupt arrived that Pid hasn't yet
   --  taken, or 0. Longest: the longest such wait, in ticks. Caller: the
   --  watched process whose call made Pid watched, if any. Fault_Page:
   --  the page of the last fault Pid was seen waiting on.

   Max_Watched : constant := 8;

   Watched : array (1 .. Max_Watched) of Watched_Record;
   Count   : Natural := 0;
   Missed  : Natural := 0;
   --  The processes that would have been watched with more room.

   Active : Boolean := False;
   Now    : Natural := 0;
   --  The ticks since Start, from 1.

   function Find (Pid : Process_Id) return Natural;
   --  The index of Pid in Watched, or 0.

   function Add
     (Pid    : Process_Id;
      Caller : Process_Id)
      return Natural;
   --  Watch Pid, and return its index, or 0 if there is no room.

   procedure Put_Seconds (Ticks : Natural);

   procedure Report (Item : Watched_Record);

   ---------
   -- Add --
   ---------

   function Add
     (Pid    : Process_Id;
      Caller : Process_Id)
      return Natural
   is
   begin
      if Count = Max_Watched then
         Missed := Missed + 1;
         return 0;
      end if;

      Count := Count + 1;
      Watched (Count) := (Pid => Pid, Caller => Caller, others => <>);
      return Count;
   end Add;

   ------------
   -- Called --
   ------------

   procedure Called (Caller, Server : Process_Id) is
   begin
      if Active
        and then Find (Caller) /= 0
        and then Find (Server) = 0
      then
         declare
            Index : constant Natural := Add (Server, Caller);
            pragma Unreferenced (Index);
         begin
            null;
         end;
      end if;
   end Called;

   ----------
   -- Find --
   ----------

   function Find (Pid : Process_Id) return Natural is
   begin
      for I in 1 .. Count loop
         if Watched (I).Pid = Pid then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   -----------------------
   -- Interrupt_Arrived --
   -----------------------

   procedure Interrupt_Arrived
     (Pid   : Process_Id;
      Taken : Boolean)
   is
      Index : Natural;
   begin
      if not Active then
         return;
      end if;

      Index := Find (Pid);
      if Index = 0 then
         Index := Add (Pid, Null_Process_Id);
      end if;

      if Index /= 0
        and then not Taken
        and then Watched (Index).Since = 0
      then
         Watched (Index).Since := Now;
      end if;
   end Interrupt_Arrived;

   ---------------------
   -- Interrupt_Taken --
   ---------------------

   procedure Interrupt_Taken (Pid : Process_Id) is
      Index : Natural;
   begin
      if not Active then
         return;
      end if;

      Index := Find (Pid);
      if Index /= 0 and then Watched (Index).Since /= 0 then
         declare
            Item : Watched_Record renames Watched (Index);
         begin
            Item.Longest := Natural'Max (Item.Longest, Now - Item.Since);
            Item.Since := 0;
         end;
      end if;
   end Interrupt_Taken;

   -----------------
   -- Put_Seconds --
   -----------------

   procedure Put_Seconds (Ticks : Natural) is
      Hundredths : constant Natural := Ticks mod 100;
   begin
      Rose.Boot.Console.Put (Natural (Ticks / 100));
      Rose.Boot.Console.Put (".");
      if Hundredths < 10 then
         Rose.Boot.Console.Put ("0");
      end if;
      Rose.Boot.Console.Put (Hundredths);
      Rose.Boot.Console.Put (" s");
   end Put_Seconds;

   ------------
   -- Report --
   ------------

   procedure Report (Item : Watched_Record) is

      procedure Put_Name (Kind : Wait_Kind);

      --------------
      -- Put_Name --
      --------------

      procedure Put_Name (Kind : Wait_Kind) is
      begin
         case Kind is
            when Ran =>
               Rose.Boot.Console.Put ("running");
            when Not_Chosen =>
               Rose.Boot.Console.Put ("ready");
            when Fault_Waiting =>
               Rose.Boot.Console.Put ("fault not yet taken by mem");
            when Fault_With_Mem =>
               Rose.Boot.Console.Put ("fault held by mem");
            when Copy_Wait =>
               Rose.Boot.Console.Put ("waiting for a copy");
            when Reply_Wait =>
               Rose.Boot.Console.Put ("waiting for a reply");
         end case;
      end Put_Name;

      Still_Waiting : constant Boolean := Item.Since /= 0;
      Longest       : constant Natural :=
                        (if Still_Waiting
                         then Natural'Max (Item.Longest, Now - Item.Since)
                         else Item.Longest);
      Waited        : Natural := 0;
      First         : Boolean := True;

   begin
      for Kind in Not_Chosen .. Wait_Kind'Last loop
         Waited := Waited + Item.Counts (Kind);
      end loop;

      if Longest < Report_Ticks and then Waited < Report_Ticks then
         return;
      end if;

      Rose.Boot.Console.Put ("checkpoint: ");
      Debug.Put (Item.Pid);
      Rose.Boot.Console.Put (":");

      if Longest > 0 then
         Rose.Boot.Console.Put (" interrupt waited ");
         Put_Seconds (Longest);
         if Still_Waiting then
            Rose.Boot.Console.Put (" (still waiting)");
         end if;
         First := False;
      end if;

      for Kind in Wait_Kind loop
         if Item.Counts (Kind) > 0 then
            if First then
               Rose.Boot.Console.Put (" ");
            else
               Rose.Boot.Console.Put (", ");
            end if;
            Put_Name (Kind);
            Rose.Boot.Console.Put (" ");
            Put_Seconds (Item.Counts (Kind));
            First := False;
         end if;
      end loop;

      if Item.Counts (Fault_Waiting) + Item.Counts (Fault_With_Mem) > 0 then
         Rose.Boot.Console.Put ("; last fault: page ");
         Rose.Boot.Console.Put (Rose.Words.Word (Item.Fault_Page) * 4096);
         if Item.Fault_Execute then
            Rose.Boot.Console.Put (" execute");
         elsif Item.Fault_Write then
            Rose.Boot.Console.Put (" write");
         else
            Rose.Boot.Console.Put (" read");
         end if;
      end if;

      if Item.Caller /= Null_Process_Id then
         Rose.Boot.Console.Put ("; called by ");
         Debug.Put (Item.Caller);
      end if;

      Rose.Boot.Console.New_Line;
   end Report;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      Count := 0;
      Missed := 0;
      Now := 1;
      Active := True;
   end Start;

   ----------
   -- Stop --
   ----------

   procedure Stop is
   begin
      if not Active then
         return;
      end if;

      for I in 1 .. Count loop
         Report (Watched (I));
      end loop;

      if Missed > 0 then
         Rose.Boot.Console.Put ("checkpoint: ");
         Rose.Boot.Console.Put (Missed);
         Rose.Boot.Console.Put (" more processes took interrupts or calls;");
         Rose.Boot.Console.Put (" only the first ");
         Rose.Boot.Console.Put (Natural (Max_Watched));
         Rose.Boot.Console.Put_Line (" were watched");
      end if;

      Active := False;
   end Stop;

   ----------
   -- Tick --
   ----------

   procedure Tick is
   begin
      if not Active then
         return;
      end if;

      Now := Now + 1;

      for I in 1 .. Count loop
         declare
            Item : Watched_Record renames Watched (I);
         begin
            if Has_Entry (Item.Pid) then
               declare
                  P    : Kernel_Process_Entry renames Entry_Of (Item.Pid).all;
                  Kind : Wait_Kind;
                  Busy : Boolean := True;
               begin
                  if P.Flags (Checkpoint_Page_Fault) then
                     Kind := Copy_Wait;
                  elsif P.State = Interrupted then

                     --  A process waiting for mem to serve a fault is
                     --  Interrupted until mem resumes it.

                     Kind := (if P.Flags (Fault_Pending)
                              then Fault_Waiting
                              else Fault_With_Mem);
                     Item.Fault_Page := P.Pending_Fault_Page;
                     Item.Fault_Write := P.Pending_Fault_Write;
                     Item.Fault_Execute := P.Pending_Fault_Execute;
                  elsif P.Flags (Wait_Reply) then
                     Kind := Reply_Wait;
                  elsif P.State = Ready then
                     Kind := Not_Chosen;
                  elsif P.State = Running then
                     Kind := Ran;
                  else
                     Kind := Ran;
                     Busy := False;
                  end if;

                  if Busy then
                     Item.Counts (Kind) := Item.Counts (Kind) + 1;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Tick;

end Rose.Kernel.Processes.Checkpoint_Waits;
