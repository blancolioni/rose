package body Rose.Kernel.Accounts is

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

   procedure Charge_Served
     (Item     : in out Account_Record;
      Endpoint : Rose.Objects.Endpoint_Id;
      Cycles   : Rose.Words.Word_64);

   --------------
   -- Allocate --
   --------------

   function Allocate return Account_Reference is
   begin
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
               return Reference_Of (Index);
            end if;
         end;
      end loop;
      return No_Account;
   end Allocate;

   -------------------
   -- Charge_Cycles --
   -------------------

   procedure Charge_Cycles
     (Charged  : Account_Reference;
      Served   : Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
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

   -------------
   -- Release --
   -------------

   procedure Release (Account : Account_Reference) is
      Index : Account_Index;
   begin
      if Account /= No_Account and then Find (Account, Index) then
         Accounts (Index).In_Use := False;
      end if;
   end Release;

   ------------------
   -- To_Object_Id --
   ------------------

   function To_Object_Id
     (Account : Account_Reference)
      return Rose.Objects.Object_Id
   is (Rose.Objects.Object_Id (Account));

end Rose.Kernel.Accounts;
