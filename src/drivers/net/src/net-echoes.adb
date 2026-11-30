package body Net.Echoes is

   use Interfaces;

   function Find_Waiting
     (Item     : Table;
      Sequence : Unsigned_16)
      return Natural;
   --  The entry of the echo Sequence that is waiting, or 0.

   function Oldest
     (Item : Table;
      Host : Host_Id)
      return Natural;
   --  The entry of Host's oldest echo, or 0 if it has none.

   ------------
   -- Cancel --
   ------------

   procedure Cancel
     (Item     : in out Table;
      Sequence : Unsigned_16)
   is
      Slot : constant Natural := Find_Waiting (Item, Sequence);
   begin
      if Slot /= 0 then
         Item.Entries (Slot).Used := False;
      end if;
   end Cancel;

   -----------
   -- Count --
   -----------

   function Count
     (Item : Table;
      Host : Host_Id)
      return Natural
   is
      Result : Natural := 0;
   begin
      for E of Item.Entries loop
         if E.Used and then E.Host = Host then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Count;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Item     : in out Table;
      Sequence : Unsigned_16;
      Host     : out Natural)
   is
      Slot : constant Natural := Find_Waiting (Item, Sequence);
   begin
      Host := 0;
      if Slot /= 0 then
         Item.Entries (Slot).State := Failed;
         Host := Item.Entries (Slot).Host;
      end if;
   end Fail;

   --------------
   -- Fail_All --
   --------------

   procedure Fail_All (Item : in out Table) is
   begin
      for E of Item.Entries loop
         if E.Used and then E.State = Waiting then
            E.State := Failed;
         end if;
      end loop;
   end Fail_All;

   ------------------
   -- Find_Waiting --
   ------------------

   function Find_Waiting
     (Item     : Table;
      Sequence : Unsigned_16)
      return Natural
   is
   begin
      for I in Item.Entries'Range loop
         if Item.Entries (I).Used
           and then Item.Entries (I).State = Waiting
           and then Item.Entries (I).Sequence = Sequence
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Waiting;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Table) return Time is
      Result : Time := Time'Last;
   begin
      for E of Item.Entries loop
         if E.Used and then E.State = Waiting and then E.Deadline < Result
         then
            Result := E.Deadline;
         end if;
      end loop;
      return Result;
   end Next_Deadline;

   ------------
   -- Oldest --
   ------------

   function Oldest
     (Item : Table;
      Host : Host_Id)
      return Natural
   is
      Result : Natural := 0;
   begin
      for I in Item.Entries'Range loop
         if Item.Entries (I).Used
           and then Item.Entries (I).Host = Host
           and then (Result = 0
                     or else Item.Entries (I).Order
                       < Item.Entries (Result).Order)
         then
            Result := I;
         end if;
      end loop;
      return Result;
   end Oldest;

   ----------------------
   -- Oldest_Has_Ended --
   ----------------------

   function Oldest_Has_Ended
     (Item : Table;
      Host : Host_Id)
      return Boolean
   is
      Slot : constant Natural := Oldest (Item, Host);
   begin
      return Slot /= 0 and then Item.Entries (Slot).State /= Waiting;
   end Oldest_Has_Ended;

   -----------
   -- Reply --
   -----------

   procedure Reply
     (Item     : in out Table;
      Sequence : Unsigned_16;
      Now      : Time;
      Host     : out Natural)
   is
      Slot : constant Natural := Find_Waiting (Item, Sequence);
   begin
      Host := 0;
      if Slot /= 0 then
         Item.Entries (Slot).State := Replied;
         Item.Entries (Slot).Round_Trip :=
           (if Now > Item.Entries (Slot).Sent
            then Now - Item.Entries (Slot).Sent
            else 0);
         Host := Item.Entries (Slot).Host;
      end if;
   end Reply;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item     : in out Table;
      Host     : Host_Id;
      Now      : Time;
      Timeout  : Time;
      Sequence : out Unsigned_16;
      Started  : out Boolean)
   is
   begin
      Sequence := 0;
      Started := False;

      for E of Item.Entries loop
         if not E.Used then
            E :=
              (Used       => True,
               Host       => Host,
               Order      => Item.Next_Order,
               Sequence   => Item.Next_Sequence,
               Sent       => Now,
               Deadline   => Now + Timeout,
               State      => Waiting,
               Round_Trip => 0);
            Sequence := Item.Next_Sequence;
            Item.Next_Sequence := Item.Next_Sequence + 1;
            Item.Next_Order := Item.Next_Order + 1;
            Started := True;
            return;
         end if;
      end loop;
   end Start;

   -----------------
   -- Take_Oldest --
   -----------------

   procedure Take_Oldest
     (Item       : in out Table;
      Host       : Host_Id;
      Result     : out Outcome;
      Round_Trip : out Time)
   is
      Slot : constant Natural := Oldest (Item, Host);
   begin
      Result := Waiting;
      Round_Trip := 0;
      if Slot /= 0 and then Item.Entries (Slot).State /= Waiting then
         Result := Item.Entries (Slot).State;
         Round_Trip := Item.Entries (Slot).Round_Trip;
         Item.Entries (Slot).Used := False;
      end if;
   end Take_Oldest;

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Table;
      Now  : Time)
   is
   begin
      for E of Item.Entries loop
         if E.Used and then E.State = Waiting and then Now >= E.Deadline
         then
            E.State := Timed_Out;
         end if;
      end loop;
   end Tick;

end Net.Echoes;
