with NTP.Selection;

package body NTP.Polling is

   use all type NTP.Packets.Reply_Kind;

   function After (Now : Moment; Wait : Nanoseconds) return Moment
   is (if Moment'Last - Now < Moment (Wait) then Moment'Last
       else Now + Moment (Wait));
   --  Now + Wait, or Moment'Last if that is past it. Wait is never
   --  negative.

   procedure Back_Off (Item : in out Poller; Now : Moment);
   --  Schedule the next round after Item.Wait, and double the wait after
   --  that, up to Max_Unset_Interval.

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Item : in out Poller; Slot : Slot_Index) is
   begin
      Item.Slots (Slot).Abandoned := True;
   end Abandon;

   ------------------
   -- All_Answered --
   ------------------

   function All_Answered (Item : Poller) return Boolean is
   begin
      for Slot in 1 .. Item.Slot_Count loop
         if not Item.Slots (Slot).Answered
           and then not Item.Slots (Slot).Abandoned
         then
            return False;
         end if;
      end loop;
      return True;
   end All_Answered;

   --------------
   -- Back_Off --
   --------------

   procedure Back_Off (Item : in out Poller; Now : Moment) is
   begin
      Item.Next_Round := After (Now, Item.Wait);
      Item.Wait := Nanoseconds'Min (Item.Wait * 2, Max_Unset_Interval);
   end Back_Off;

   ------------------
   -- Finish_Round --
   ------------------

   procedure Finish_Round
     (Item    : in out Poller;
      Now     : Moment;
      Trusted : Boolean;
      Correct : out Boolean;
      Offset  : out Nanoseconds)
   is
      Samples : NTP.Selection.Sample_Array (1 .. Round_Size);
      Last    : Natural := 0;
   begin
      Correct := False;
      Offset := 0;

      for Slot in 1 .. Item.Slot_Count loop
         if Item.Slots (Slot).Answered
           and then not Item.Slots (Slot).Abandoned
         then
            Last := Last + 1;
            Samples (Last) :=
              (Offset     => Item.Slots (Slot).Offset,
               Round_Trip => Item.Slots (Slot).Delay_Of);
         end if;
      end loop;

      Item.Slot_Count := 0;

      declare
         Choice : constant NTP.Selection.Choice :=
                    NTP.Selection.Choose (Samples (1 .. Last));
      begin
         if not Choice.Agreed then
            Back_Off (Item, Now);
            return;
         end if;

         if Item.Have_Refused
           and then abs (Choice.Offset - Item.Refused)
                    <= NTP.Selection.Tolerance
         then

            --  The servers still say what the clock refused: leave it to
            --  the administrator, and ask again as if they disagreed.

            Back_Off (Item, Now);
            return;
         end if;

         Item.Have_Refused := False;
         Item.Next_Start := 1;
         Correct := not Trusted or else abs Choice.Offset > Step_Threshold;
         Offset := Choice.Offset;

         --  The clock is set, or will be when the correction is made:
         --  ask rarely from now on.

         Item.Next_Round := After (Now, Set_Interval);
         Item.Wait := First_Interval;
      end;
   end Finish_Round;

   ----------------
   -- Next_Event --
   ----------------

   function Next_Event (Item : Poller) return Moment is
   begin
      if In_Round (Item) then
         return Item.Round_Ends;
      else
         return Item.Next_Round;
      end if;
   end Next_Event;

   ------------------------
   -- Read_Without_Start --
   ------------------------

   procedure Read_Without_Start
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Poller)
   is
      Old : Poller_Without_Start;
   begin
      Poller_Without_Start'Read (Stream, Old);
      Item :=
        (Servers      => Old.Servers,
         Server_Count => Old.Server_Count,
         Wait         => Old.Wait,
         Next_Round   => Old.Next_Round,
         Round_Ends   => Old.Round_Ends,
         Slots        => Old.Slots,
         Slot_Count   => Old.Slot_Count,
         Have_Refused => Old.Have_Refused,
         Refused      => Old.Refused,
         Next_Start   => 1);
   end Read_Without_Start;

   -------------
   -- Refused --
   -------------

   procedure Refused
     (Item   : in out Poller;
      Now    : Moment;
      Offset : Nanoseconds)
   is
   begin
      Item.Have_Refused := True;
      Item.Refused := Offset;
      Back_Off (Item, Now);
   end Refused;

   --------------
   -- Restored --
   --------------

   procedure Restored (Item : in out Poller; Now : Moment) is
   begin
      for Server of Item.Servers loop
         Server.Dropped := False;
         Server.Next_Allowed := 0;
         Server.Interval := Server_Interval;
      end loop;
      Item.Slot_Count := 0;
      Item.Wait := First_Interval;
      Item.Next_Round := Now;
      Item.Have_Refused := False;
      Item.Next_Start := 1;
   end Restored;

   -----------
   -- Retry --
   -----------

   procedure Retry (Item : in out Poller; Now : Moment) is
   begin
      Item.Slot_Count := 0;
      Back_Off (Item, Now);
   end Retry;

   -----------------
   -- Set_Servers --
   -----------------

   procedure Set_Servers (Item : in out Poller; Names : Name_Array) is
      Old       : constant Server_Array := Item.Servers;
      Old_Count : constant Server_Count := Item.Server_Count;
      Count     : Server_Count := 0;
   begin
      Item.Servers := (others => <>);

      for Name of Names loop
         exit when Count = Max_Servers;

         if Name.Length > 0
           and then (for all I in 1 .. Count =>
                       Image (Item.Servers (I).Name) /= Image (Name))
         then
            Count := Count + 1;
            Item.Servers (Count).Name := Name;
            for I in 1 .. Old_Count loop
               if Image (Old (I).Name) = Image (Name) then
                  Item.Servers (Count) := Old (I);
                  exit;
               end if;
            end loop;
         end if;
      end loop;

      Item.Server_Count := Count;
   end Set_Servers;

   -----------
   -- Start --
   -----------

   procedure Start (Item : out Poller; Now : Moment) is
   begin
      Item := (Next_Round => Now, others => <>);
   end Start;

   -----------------
   -- Start_Round --
   -----------------

   procedure Start_Round
     (Item    : in out Poller;
      Now     : Moment;
      Trusted : Boolean;
      Servers : out Slot_Servers;
      Slots   : out Slot_Count)
   is
      function Following (Index : Server_Index) return Server_Index
      is (if Index >= Item.Server_Count then 1 else Index + 1);

      Index : Server_Index :=
                (if Item.Next_Start > Item.Server_Count then 1
                 else Item.Next_Start);
   begin
      Servers := (others => 1);
      Slots := 0;

      for Looked_At in 1 .. Item.Server_Count loop
         exit when Slots = Round_Size;

         declare
            Server : Server_Record renames Item.Servers (Index);
         begin
            if not Server.Dropped
              and then (not Trusted or else Server.Next_Allowed <= Now)
            then
               Slots := Slots + 1;
               Servers (Slots) := Index;
               Server.Next_Allowed := After (Now, Server.Interval);
               Item.Slots (Slots) := (Server => Index, others => <>);
               Item.Next_Start := Following (Index);
            end if;
         end;
         Index := Following (Index);
      end loop;

      Item.Slot_Count := Slots;

      if Slots = 0 then
         Back_Off (Item, Now);
      else
         Item.Round_Ends := After (Now, Reply_Window);
      end if;
   end Start_Round;

   ----------------
   -- Take_Reply --
   ----------------

   procedure Take_Reply
     (Item  : in out Poller;
      Slot  : Slot_Index;
      Reply : NTP.Packets.Reply)
   is
      Current : Slot_Record renames Item.Slots (Slot);
      Server  : Server_Record renames Item.Servers (Current.Server);
   begin
      if Current.Abandoned then
         return;
      end if;

      case Reply.Kind is
         when Usable =>
            if not Current.Answered then
               Current.Answered := True;
               Current.Offset := Reply.Offset;
               Current.Delay_Of := Reply.Round_Trip;
            end if;
         when Kiss_Rate =>
            Server.Interval :=
              Nanoseconds'Min (Server.Interval * 2, Max_Server_Interval);
            Server.Next_Allowed :=
              Moment'Max (Server.Next_Allowed,
                          Item.Round_Ends - Moment (Reply_Window)
                          + Moment (Server.Interval));
            Current.Abandoned := True;
         when Kiss_Deny =>
            Server.Dropped := True;
            Current.Abandoned := True;
         when others =>
            null;
      end case;
   end Take_Reply;

   -------------
   -- To_Name --
   -------------

   function To_Name (Text : String) return Server_Name is
      Result : Server_Name;
   begin
      Result.Length := Text'Length;
      Result.Text (1 .. Text'Length) := Text;
      return Result;
   end To_Name;

end NTP.Polling;
