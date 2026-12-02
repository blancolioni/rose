with DNS.Messages;

package body DNS.Resolvers is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   procedure Finish
     (Item    : in out Resolver;
      Query   : Query_Id;
      State   : Outcome;
      Failure : Failure_Kind := No_Failure);

   procedure Keep
     (Item    : in out Resolver;
      Now     : Time;
      Name    : Name_Text;
      Address : IPv4_Address;
      TTL     : Interfaces.Unsigned_32);
   --  Put Name's address in the cache, for TTL seconds.

   function Same (Left, Right : Name_Text) return Boolean;
   --  True if Left and Right are the same name.

   procedure Send_Query
     (Item  : in out Resolver;
      Query : Query_Id;
      Now   : Time);
   --  Send Query to the next name server, or fail it if it has been sent
   --  Rounds times to each, or has waited Server_Wait for a server.

   -------------
   -- Address --
   -------------

   function Address
     (Item  : Resolver;
      Query : Query_Id)
      return IPv4_Address
   is (Item.Queries (Query).Address);

   -----------------
   -- Cache_Count --
   -----------------

   function Cache_Count (Item : Resolver) return Natural is
      Count : Natural := 0;
   begin
      for Cached of Item.Cache loop
         if Cached.Used then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Cache_Count;

   -----------------
   -- Empty_Cache --
   -----------------

   procedure Empty_Cache (Item : in out Resolver) is
   begin
      Item.Cache := (others => <>);
   end Empty_Cache;

   -------------
   -- Failure --
   -------------

   function Failure
     (Item  : Resolver;
      Query : Query_Id)
      return Failure_Kind
   is (Item.Queries (Query).Failure);

   ----------
   -- Find --
   ----------

   function Find
     (Item : Resolver;
      Name : Name_Text)
      return Query_Id
   is
   begin
      for Id in Item.Queries'Range loop
         if Item.Queries (Id).Used and then Same (Item.Queries (Id).Name, Name)
         then
            return Id;
         end if;
      end loop;
      return No_Query;
   end Find;

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Item    : in out Resolver;
      Query   : Query_Id;
      State   : Outcome;
      Failure : Failure_Kind := No_Failure)
   is
   begin
      Item.Queries (Query).State := State;
      Item.Queries (Query).Failure := Failure;
      Item.Queries (Query).Deadline := Time'Last;
      Item.Finished := True;
   end Finish;

   ---------------------
   -- Forget_Finished --
   ---------------------

   procedure Forget_Finished (Item : in out Resolver) is
   begin
      for Query of Item.Queries loop
         if Query.Used and then Query.State /= Waiting then
            Query := (others => <>);
         end if;
      end loop;
      Item.Finished := False;
   end Forget_Finished;

   ------------------
   -- Has_Finished --
   ------------------

   function Has_Finished (Item : Resolver) return Boolean
   is (Item.Finished);

   ----------
   -- Keep --
   ----------

   procedure Keep
     (Item    : in out Resolver;
      Now     : Time;
      Name    : Name_Text;
      Address : IPv4_Address;
      TTL     : Interfaces.Unsigned_32)
   is
      Expires : constant Time :=
        Now + Time (Interfaces.Unsigned_32'Min (TTL, Max_TTL)) * 1_000;
      Slot    : Positive := Item.Cache'First;
   begin
      for I in Item.Cache'Range loop
         declare
            Cached : Cache_Entry renames Item.Cache (I);
         begin
            if Cached.Used and then Same (Cached.Name, Name) then
               Slot := I;
               exit;
            elsif not Cached.Used or else Cached.Expires <= Now then
               Slot := I;
            elsif Item.Cache (Slot).Used
              and then Item.Cache (Slot).Expires > Now
              and then Cached.Expires < Item.Cache (Slot).Expires
            then
               Slot := I;
            end if;
         end;
      end loop;

      Item.Cache (Slot) :=
        (Used => True, Name => Name, Address => Address, Expires => Expires);
   end Keep;

   ------------
   -- Lookup --
   ------------

   procedure Lookup
     (Item    : in out Resolver;
      Now     : Time;
      Name    : Name_Text;
      Random  : not null Random_Function;
      Query   : out Query_Id;
      Found   : out Boolean;
      Address : out IPv4_Address)
   is
   begin
      Query := No_Query;
      Found := False;
      Address := 0;

      for Cached of Item.Cache loop
         if Cached.Used and then Cached.Expires > Now
           and then Same (Cached.Name, Name)
         then
            Found := True;
            Address := Cached.Address;
            return;
         end if;
      end loop;

      Query := Find (Item, Name);
      if Query /= No_Query and then Item.Queries (Query).State = Waiting then
         return;
      end if;

      Query := No_Query;
      for Id in Item.Queries'Range loop
         if not Item.Queries (Id).Used then
            Query := Id;
            exit;
         end if;
      end loop;

      if Query = No_Query then
         return;
      end if;

      Item.Queries (Query) :=
        (Used     => True,
         Name     => Name,
         Id       => Random.all,
         State    => Waiting,
         Address  => 0,
         Failure  => No_Failure,
         Tries    => 0,
         Started  => Now,
         Deadline => Now);
      Send_Query (Item, Query, Now);
   end Lookup;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Resolver) return Time is
      Result : Time := Time'Last;
   begin
      for Query of Item.Queries loop
         if Query.Used and then Query.State = Waiting then
            Result := Time'Min (Result, Query.Deadline);
         end if;
      end loop;
      return Result;
   end Next_Deadline;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Item   : in out Resolver;
      Now    : Time;
      Server : Server_Index;
      Data   : Octets)
   is
      pragma Unreferenced (Server);
      use all type DNS.Messages.Answer_Kind;
   begin
      for Id in Item.Queries'Range loop
         declare
            Query : Query_Record renames Item.Queries (Id);
         begin
            if Query.Used and then Query.State = Waiting then
               declare
                  Answer : constant DNS.Messages.Answer :=
                    DNS.Messages.Parse (Data, Query.Id, Query.Name);
               begin
                  case Answer.Kind is
                     when Malformed | Other_Query =>
                        null;
                     when Address =>
                        Query.Address := Answer.Address;
                        Finish (Item, Id, Answered);
                        if Answer.TTL > 0 then
                           Keep (Item, Now, Query.Name, Answer.Address,
                                 Answer.TTL);
                        end if;
                     when No_Such_Name =>
                        Finish (Item, Id, Failed, No_Such_Name);
                     when No_Address =>
                        Finish (Item, Id, Failed, No_Address);
                     when Server_Failure =>
                        Send_Query (Item, Id, Now);
                  end case;
               end;
            end if;
         end;
      end loop;
   end Receive;

   --------------
   -- Restored --
   --------------

   procedure Restored
     (Item : in out Resolver;
      Now  : Time)
   is
   begin
      Empty_Cache (Item);
      for Query of Item.Queries loop
         if Query.Used and then Query.State = Waiting then
            Query.Tries := 0;
            Query.Started := Now;
            Query.Deadline := Now;
         end if;
      end loop;
   end Restored;

   ----------
   -- Same --
   ----------

   function Same (Left, Right : Name_Text) return Boolean is
   begin
      return Image (Left) = Image (Right);
   end Same;

   ----------------
   -- Send_Query --
   ----------------

   procedure Send_Query
     (Item  : in out Resolver;
      Query : Query_Id;
      Now   : Time)
   is
      Current : Query_Record renames Item.Queries (Query);
      Total   : constant Natural := Natural (Item.Server_Total);
   begin
      if Total = 0 then
         if Now - Current.Started >= Server_Wait then
            Finish (Item, Query, Failed, No_Answer);
         else
            Current.Deadline :=
              Time'Min (Now + Retry_Time, Current.Started + Server_Wait);
         end if;
      elsif Current.Tries >= Rounds * Total then
         Finish (Item, Query, Failed, No_Answer);
      else
         declare
            Data : Octets (1 .. DNS.Messages.Query_Size (Current.Name));
         begin
            DNS.Messages.Put_Query (Data, Current.Id, Current.Name);
            Item.Link.Send
              (Server_Index (Current.Tries mod Total + 1), Data);
         end;
         Current.Tries := Current.Tries + 1;
         Current.Deadline := Now + Retry_Time;
         Item.Sent_Count := Item.Sent_Count + 1;
      end if;
   end Send_Query;

   ----------
   -- Sent --
   ----------

   function Sent (Item : Resolver) return Counter
   is (Item.Sent_Count);

   -------------
   -- Servers --
   -------------

   function Servers (Item : Resolver) return Server_List
   is (Item.Servers (1 .. Item.Server_Total));

   -----------------
   -- Set_Servers --
   -----------------

   procedure Set_Servers
     (Item    : in out Resolver;
      Servers : Server_List)
   is
   begin
      Item.Server_Total := Server_Count (Servers'Length);
      Item.Servers := (others => 0);
      Item.Servers (1 .. Item.Server_Total) := Servers;
   end Set_Servers;

   -----------
   -- State --
   -----------

   function State
     (Item  : Resolver;
      Query : Query_Id)
      return Outcome
   is (Item.Queries (Query).State);

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Resolver;
      Now  : Time)
   is
   begin
      for Id in Item.Queries'Range loop
         if Item.Queries (Id).Used
           and then Item.Queries (Id).State = Waiting
           and then Item.Queries (Id).Deadline <= Now
         then
            Send_Query (Item, Id, Now);
         end if;
      end loop;
   end Tick;

end DNS.Resolvers;
