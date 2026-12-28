with System.Storage_Elements;

with Rose.Addresses;

with Rose.Kernel.Clock;
with Rose.Kernel.Heap;

package body Rose.Kernel.Accounts is

   use type Rose.Words.Word;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;
   use type Rose.Objects.Endpoint_Id;

   type Account_Index is range 1 .. Max_Accounts;

   type Served_Index is range 1 .. Max_Tracked;

   type Served_Entry is
      record
         Endpoint : Rose.Objects.Endpoint_Id := 0;
         Cycles   : Rose.Words.Word_64 := 0;
      end record;

   type Served_Array is array (Served_Index) of Served_Entry;

   type Account_Record is
      record
         In_Use         : Boolean := False;
         Generation     : Rose.Words.Word_32 := 0;
         Cycles         : Rose.Words.Word_64 := 0;
         Calls          : Rose.Words.Word_64 := 0;
         Read_Faults    : Rose.Words.Word_64 := 0;
         Write_Faults   : Rose.Words.Word_64 := 0;
         Execute_Faults : Rose.Words.Word_64 := 0;
         Served         : Served_Array;
         Served_Count   : Natural range 0 .. Max_Tracked := 0;
         Other_Served   : Rose.Words.Word_64 := 0;
      end record;

   Accounts : array (Account_Index) of Account_Record;

   Index_Bits : constant := 256;
   --  A reference is the index plus the generation times this.

   Max_Generation : constant := 2 ** 24 - 1;

   Records_Per_Page : constant :=
                        Rose.Addresses.Physical_Page_Bytes
                          / Rose.Account_Readings.Trace_Record_Bytes;

   Trace_Heap_Floor : constant := 48 * 1024;
   --  A trace takes a page from the heap only while the heap has more
   --  than this left. The kernel asks mem for more heap when it has 64 KiB
   --  or less (Rose.Kernel.Processes.Queue), so a trace can go on growing,
   --  but never takes what the kernel needs meanwhile.

   Max_Slots : constant := 255;
   --  Processes that a trace can name. A process that comes after these
   --  is named zero.

   type Trace_Page_Array is
     array (1 .. Rose.Account_Readings.Max_Trace_Pages)
     of Rose.Addresses.Physical_Page_Address;

   type Slot_Array is array (1 .. Max_Slots) of Rose.Words.Word;
   --  The pid of each of a trace's processes, by its number in the trace;
   --  zero for one whose pid has been given to another.

   type Trace_State is
      record
         Account    : Account_Reference := No_Account;
         Limit      : Natural := 0;
         Pages      : Trace_Page_Array := (others => 0);
         Page_Count : Natural := 0;
         Written    : Natural := 0;
         Dropped    : Natural := 0;
         Slots      : Slot_Array := (others => 0);
         Slot_Count : Natural := 0;
      end record;

   Trace : Trace_State;
   --  The one account that has a trace, if any (#2413).

   function Reference_Of
     (Index : Account_Index)
      return Account_Reference
   is (Account_Reference
         (Accounts (Index).Generation * Index_Bits
          + Rose.Words.Word_32 (Index)));

   function Find
     (Account : Account_Reference;
      Index   : out Account_Index)
      return Boolean;
   --  True if Account refers to an account in use, which is then at
   --  Index.

   function Is_Traced (Account : Account_Reference) return Boolean
   is (Trace.Account /= No_Account and then Account = Trace.Account);

   procedure Charge_Served
     (Item     : in out Account_Record;
      Endpoint : Rose.Objects.Endpoint_Id;
      Cycles   : Rose.Words.Word_64);

   function New_Slot (Process : Rose.Words.Word) return Rose.Words.Word_16;
   --  Process's number in the trace, as a new process of the trace.

   procedure Put_Record
     (Kind    : Rose.Words.Word_16;
      Process : Rose.Words.Word_16;
      Other   : Rose.Words.Word_16;
      Value   : Rose.Words.Word_64);
   --  Add a record to the trace, at the counter's value now; or, if there
   --  is no room, count it as dropped. Once one is dropped, so are all
   --  after it, so that the trace is whole up to where it stops.

   function Record_Address (Index : Natural) return System.Address;
   --  Where the trace's record Index, from zero, is kept.

   function Slot_Of (Process : Rose.Words.Word) return Rose.Words.Word_16;
   --  Process's number in the trace, from 1, given it if it has none; zero
   --  for no process, or for one when the trace can name no more.

   --------------
   -- Allocate --
   --------------

   function Allocate (Trace_Pages : Natural := 0) return Account_Reference is
   begin
      if Trace_Pages > 0
        and then (not Can_Trace
                  or else Trace_Pages > Rose.Account_Readings.Max_Trace_Pages)
      then
         return No_Account;
      end if;

      for Index in Accounts'Range loop
         declare
            Item       : Account_Record renames Accounts (Index);
            Generation : constant Rose.Words.Word_32 :=
                           (if Item.Generation >= Max_Generation
                            then 1 else Item.Generation + 1);
         begin
            if not Item.In_Use then
               Item := (In_Use     => True,
                        Generation => Generation,
                        others     => <>);
               if Trace_Pages > 0 then
                  Trace := (Account => Reference_Of (Index),
                            Limit   => Trace_Pages,
                            others  => <>);
               end if;
               return Reference_Of (Index);
            end if;
         end;
      end loop;
      return No_Account;
   end Allocate;

   ---------------
   -- Can_Trace --
   ---------------

   function Can_Trace return Boolean is
   begin
      return Trace.Account = No_Account;
   end Can_Trace;

   -------------------
   -- Charge_Cycles --
   -------------------

   procedure Charge_Cycles
     (Charged  : Account_Reference;
      Served   : Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
      Process  : Rose.Words.Word;
      Cycles   : Rose.Words.Word_64)
   is
      Index : Account_Index;
   begin
      if Charged /= No_Account and then Find (Charged, Index) then
         Accounts (Index).Cycles := Accounts (Index).Cycles + Cycles;
      end if;

      if Served /= No_Account
        and then Served /= Charged
        and then Find (Served, Index)
      then
         Charge_Served (Accounts (Index), Endpoint, Cycles);
      end if;

      if Is_Traced (Charged) or else Is_Traced (Served) then
         Put_Record
           (Rose.Account_Readings.Trace_Run, Slot_Of (Process), 0, Cycles);
      end if;
   end Charge_Cycles;

   -------------------
   -- Charge_Served --
   -------------------

   procedure Charge_Served
     (Item     : in out Account_Record;
      Endpoint : Rose.Objects.Endpoint_Id;
      Cycles   : Rose.Words.Word_64)
   is
   begin
      for Index in 1 .. Served_Index'Base (Item.Served_Count) loop
         if Item.Served (Index).Endpoint = Endpoint then
            Item.Served (Index).Cycles := Item.Served (Index).Cycles + Cycles;
            return;
         end if;
      end loop;

      if Item.Served_Count < Max_Tracked then
         Item.Served_Count := Item.Served_Count + 1;
         Item.Served (Served_Index (Item.Served_Count)) :=
           (Endpoint => Endpoint, Cycles => Cycles);
      else

         --  The smallest entry's time goes to the rest, and Endpoint
         --  takes its place, so that one served often in small spans,
         --  as mem's Page_Fault is, still gets an entry.

         declare
            Smallest : Served_Index := Served_Index'First;
         begin
            for Index in Item.Served'Range loop
               if Item.Served (Index).Cycles
                 < Item.Served (Smallest).Cycles
               then
                  Smallest := Index;
               end if;
            end loop;

            Item.Other_Served :=
              Item.Other_Served + Item.Served (Smallest).Cycles;
            Item.Served (Smallest) :=
              (Endpoint => Endpoint, Cycles => Cycles);
         end;
      end if;
   end Charge_Served;

   ----------------
   -- Count_Call --
   ----------------

   procedure Count_Call (Account : Account_Reference) is
      Index : Account_Index;
   begin
      if Account /= No_Account and then Find (Account, Index) then
         Accounts (Index).Calls := Accounts (Index).Calls + 1;
      end if;
   end Count_Call;

   -----------------
   -- Count_Fault --
   -----------------

   procedure Count_Fault
     (Account : Account_Reference;
      Write   : Boolean;
      Execute : Boolean)
   is
      Index : Account_Index;
   begin
      if Account /= No_Account and then Find (Account, Index) then
         declare
            Item : Account_Record renames Accounts (Index);
         begin
            if Write then
               Item.Write_Faults := Item.Write_Faults + 1;
            elsif Execute then
               Item.Execute_Faults := Item.Execute_Faults + 1;
            else
               Item.Read_Faults := Item.Read_Faults + 1;
            end if;
         end;
      end if;
   end Count_Fault;

   ----------
   -- Find --
   ----------

   function Find
     (Account : Account_Reference;
      Index   : out Account_Index)
      return Boolean
   is
      Low : constant Rose.Words.Word_32 :=
              Rose.Words.Word_32 (Account) mod Index_Bits;
   begin
      Index := Account_Index'First;
      if Low < 1 or else Low > Max_Accounts then
         return False;
      end if;

      Index := Account_Index (Low);
      return Accounts (Index).In_Use
        and then Reference_Of (Index) = Account;
   end Find;

   --------------------
   -- From_Object_Id --
   --------------------

   function From_Object_Id
     (Id : Rose.Objects.Object_Id)
      return Account_Reference
   is
      use type Rose.Objects.Object_Id;
   begin
      return (if Id > Rose.Objects.Object_Id (Rose.Words.Word_32'Last)
              then No_Account
              else Account_Reference (Id));
   end From_Object_Id;

   --------------
   -- Is_Valid --
   --------------

   function Is_Valid (Account : Account_Reference) return Boolean is
      Index : Account_Index;
   begin
      return Account /= No_Account and then Find (Account, Index);
   end Is_Valid;

   --------------
   -- New_Slot --
   --------------

   function New_Slot (Process : Rose.Words.Word) return Rose.Words.Word_16 is
   begin
      for Slot in 1 .. Trace.Slot_Count loop
         if Trace.Slots (Slot) = Process then
            Trace.Slots (Slot) := 0;
         end if;
      end loop;

      if Process = 0 or else Trace.Slot_Count >= Max_Slots then
         return 0;
      end if;

      Trace.Slot_Count := Trace.Slot_Count + 1;
      Trace.Slots (Trace.Slot_Count) := Process;
      return Rose.Words.Word_16 (Trace.Slot_Count);
   end New_Slot;

   ----------------
   -- Put_Record --
   ----------------

   procedure Put_Record
     (Kind    : Rose.Words.Word_16;
      Process : Rose.Words.Word_16;
      Other   : Rose.Words.Word_16;
      Value   : Rose.Words.Word_64)
   is
      Page : constant Positive := Trace.Written / Records_Per_Page + 1;
   begin
      if Trace.Dropped > 0 then
         Trace.Dropped := Trace.Dropped + 1;
         return;
      end if;

      if Page > Trace.Page_Count then
         if Page > Trace.Limit
           or else Rose.Kernel.Heap.Available_Heap <= Trace_Heap_Floor
         then
            Trace.Dropped := 1;
            return;
         end if;
         Trace.Pages (Page) := Rose.Kernel.Heap.Allocate_Page;
         Trace.Page_Count := Page;
      end if;

      declare
         Item : Rose.Account_Readings.Trace_Record
           with Import, Address => Record_Address (Trace.Written);
      begin
         Item := (Counter  => Rose.Kernel.Clock.Read_Counter,
                  Value    => Value,
                  Kind     => Kind,
                  Process  => Process,
                  Other    => Other,
                  Reserved => 0);
      end;

      Trace.Written := Trace.Written + 1;
   end Put_Record;

   ----------
   -- Read --
   ----------

   procedure Read
     (Account : Account_Reference;
      Reading : out Rose.Account_Readings.Account_Reading)
   is
      Index : Account_Index;
   begin
      Reading := (Served => (others => (0, 0)), others => 0);

      if Account = No_Account or else not Find (Account, Index) then
         return;
      end if;

      declare
         Item : Account_Record renames Accounts (Index);
      begin
         Reading.Cycles := Item.Cycles;
         Reading.Calls := Item.Calls;
         Reading.Read_Faults := Item.Read_Faults;
         Reading.Write_Faults := Item.Write_Faults;
         Reading.Execute_Faults := Item.Execute_Faults;
         Reading.Other_Served := Item.Other_Served;

         --  The largest entries, largest first, and the others in the
         --  rest.

         declare
            Taken : array (Served_Index) of Boolean := (others => False);
            Count : constant Natural :=
                      Natural'Min (Item.Served_Count, Max_Served);
         begin
            for Position in 1 .. Count loop
               declare
                  Largest : Served_Index := Served_Index'First;
                  Found   : Boolean := False;
               begin
                  for I in 1 .. Served_Index'Base (Item.Served_Count) loop
                     if not Taken (I)
                       and then (not Found
                                 or else Item.Served (I).Cycles
                                   > Item.Served (Largest).Cycles)
                     then
                        Largest := I;
                        Found := True;
                     end if;
                  end loop;
                  Taken (Largest) := True;
                  Reading.Served (Position) :=
                    (Endpoint =>
                       Rose.Words.Word_64 (Item.Served (Largest).Endpoint),
                     Cycles   => Item.Served (Largest).Cycles);
               end;
            end loop;

            for I in 1 .. Served_Index'Base (Item.Served_Count) loop
               if not Taken (I) then
                  Reading.Other_Served :=
                    Reading.Other_Served + Item.Served (I).Cycles;
               end if;
            end loop;

            Reading.Served_Count := Rose.Words.Word_64 (Count);
         end;
      end;
   end Read;

   ----------------
   -- Read_Trace --
   ----------------

   procedure Read_Trace
     (Account : Account_Reference;
      First   : Natural;
      Into    : System.Address;
      Room    : Natural;
      Copied  : out Natural;
      Written : out Natural;
      Dropped : out Natural)
   is
      use System.Storage_Elements;
   begin
      Copied := 0;
      Written := 0;
      Dropped := 0;

      if not Is_Traced (Account) then
         return;
      end if;

      Written := Trace.Written;
      Dropped := Trace.Dropped;

      while Copied < Room and then First < Trace.Written - Copied loop
         declare
            Source : constant Rose.Account_Readings.Trace_Record
              with Import, Address => Record_Address (First + Copied);
            Target : Rose.Account_Readings.Trace_Record
              with Import,
                   Address =>
                     Into
                     + Storage_Offset
                         (Copied * Rose.Account_Readings.Trace_Record_Bytes);
         begin
            Target := Source;
         end;
         Copied := Copied + 1;
      end loop;
   end Read_Trace;

   --------------------
   -- Record_Address --
   --------------------

   function Record_Address (Index : Natural) return System.Address is
      use System.Storage_Elements;
   begin
      return Rose.Kernel.Heap.Page_Address
        (Trace.Pages (Index / Records_Per_Page + 1))
        + Storage_Offset
            ((Index mod Records_Per_Page)
             * Rose.Account_Readings.Trace_Record_Bytes);
   end Record_Address;

   -------------
   -- Release --
   -------------

   procedure Release (Account : Account_Reference) is
      Index : Account_Index;
   begin
      if Account /= No_Account and then Find (Account, Index) then
         Accounts (Index).In_Use := False;
         if Is_Traced (Account) then
            for Page in 1 .. Trace.Page_Count loop
               Rose.Kernel.Heap.Free_Page (Trace.Pages (Page));
            end loop;
            Trace := (others => <>);
         end if;
      end if;
   end Release;

   -------------
   -- Slot_Of --
   -------------

   function Slot_Of (Process : Rose.Words.Word) return Rose.Words.Word_16 is
   begin
      if Process = 0 then
         return 0;
      end if;

      for Slot in 1 .. Trace.Slot_Count loop
         if Trace.Slots (Slot) = Process then
            return Rose.Words.Word_16 (Slot);
         end if;
      end loop;

      return New_Slot (Process);
   end Slot_Of;

   ------------------
   -- To_Object_Id --
   ------------------

   function To_Object_Id
     (Account : Account_Reference)
      return Rose.Objects.Object_Id
   is (Rose.Objects.Object_Id (Account));

   -------------------
   -- Trace_Created --
   -------------------

   procedure Trace_Created
     (Account : Account_Reference;
      Child   : Rose.Words.Word;
      Creator : Rose.Words.Word)
   is
   begin
      if Is_Traced (Account) then
         declare
            Creator_Slot : constant Rose.Words.Word_16 := Slot_Of (Creator);
         begin
            Put_Record
              (Rose.Account_Readings.Trace_Created,
               New_Slot (Child), Creator_Slot, 0);
         end;
      end if;
   end Trace_Created;

   ---------------
   -- Trace_End --
   ---------------

   procedure Trace_End
     (Account : Account_Reference;
      Server  : Rose.Words.Word)
   is
   begin
      if Is_Traced (Account) then
         Put_Record (Rose.Account_Readings.Trace_End, Slot_Of (Server), 0, 0);
      end if;
   end Trace_End;

   -----------------
   -- Trace_Serve --
   -----------------

   procedure Trace_Serve
     (Account  : Account_Reference;
      Server   : Rose.Words.Word;
      Caller   : Rose.Words.Word;
      Endpoint : Rose.Objects.Endpoint_Id;
      Fault    : Boolean)
   is
   begin
      if Is_Traced (Account) then
         declare
            Server_Slot : constant Rose.Words.Word_16 := Slot_Of (Server);
            Caller_Slot : constant Rose.Words.Word_16 := Slot_Of (Caller);
         begin
            Put_Record
              (Kind    =>
                 (if Fault then Rose.Account_Readings.Trace_Fault
                  else Rose.Account_Readings.Trace_Serve),
               Process => Server_Slot,
               Other   => Caller_Slot,
               Value   => Rose.Words.Word_64 (Endpoint));
         end;
      end if;
   end Trace_Serve;

end Rose.Kernel.Accounts;
