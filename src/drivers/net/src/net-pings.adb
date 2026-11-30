with Net.ICMP;
with Net.IPv4;

package body Net.Pings is

   use Interfaces;
   use type Ada.Streams.Stream_Element;
   use type Net.Links.Send_Result;

   procedure Echo_Failed
     (Item     : in out Pinger;
      Message  : Octets);
   --  Message is the start of an ICMP message that this pinger sent, or
   --  at least its first 8 bytes: if it is one of its echo requests, the
   --  echo fails.

   ------------------
   -- Clear_Ended --
   ------------------

   procedure Clear_Ended (Item : in out Pinger) is
   begin
      Item.Ended := False;
   end Clear_Ended;

   ------------
   -- Counts --
   ------------

   function Counts (Item : Pinger) return Statistics is
   begin
      return Item.Stats;
   end Counts;

   ----------
   -- Echo --
   ----------

   procedure Echo
     (Item        : in out Pinger;
      Now         : Time;
      Host        : Net.Echoes.Host_Id;
      Destination : IPv4_Address;
      Timeout     : Time;
      Started     : out Boolean)
   is
      Sequence : Unsigned_16;
      Data     : Octets (1 .. Echo_Data_Size);
      Message  : Octets (1 .. ICMP.Header_Size + Echo_Data_Size) :=
                   (others => 0);
      Result   : Net.Links.Send_Result;
   begin
      Net.Echoes.Start
        (Item.Echoes, Host, Now, Timeout, Sequence, Started);
      if not Started then
         return;
      end if;

      for I in Data'Range loop
         Data (I) := Octet (I - Data'First);
      end loop;

      ICMP.Put_Echo
        (Message, ICMP.Echo_Request, Item.Identifier, Sequence, Data);
      Item.Link.Send
        (Now, Destination, IPv4.Protocol_ICMP, Message, Result);

      if Result not in Net.Links.Sent | Net.Links.Held then
         Net.Echoes.Cancel (Item.Echoes, Sequence);
         Started := False;
      end if;
   end Echo;

   -----------------
   -- Echo_Failed --
   -----------------

   procedure Echo_Failed
     (Item     : in out Pinger;
      Message  : Octets)
   is
      F    : constant Index := Message'First;
      Host : Natural;
   begin
      if Message'Length >= ICMP.Header_Size
        and then Message (F) = ICMP.Echo_Request
        and then Get_16 (Message, F + 4) = Item.Identifier
      then
         Net.Echoes.Fail (Item.Echoes, Get_16 (Message, F + 6), Host);
         if Host /= 0 then
            Item.Ended := True;
         end if;
      end if;
   end Echo_Failed;

   --------------
   -- Fail_All --
   --------------

   procedure Fail_All (Item : in out Pinger) is
   begin
      Net.Echoes.Fail_All (Item.Echoes);
      Item.Ended := True;
   end Fail_All;

   ---------------
   -- Has_Ended --
   ---------------

   function Has_Ended (Item : Pinger) return Boolean is
   begin
      return Item.Ended;
   end Has_Ended;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Pinger) return Time is
   begin
      return Net.Echoes.Next_Deadline (Item.Echoes);
   end Next_Deadline;

   ----------------------
   -- Oldest_Has_Ended --
   ----------------------

   function Oldest_Has_Ended
     (Item : Pinger;
      Host : Net.Echoes.Host_Id)
      return Boolean
   is
   begin
      return Net.Echoes.Oldest_Has_Ended (Item.Echoes, Host);
   end Oldest_Has_Ended;

   -------------
   -- Receive --
   -------------

   overriding procedure Receive
     (Item        : in out Pinger;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      Message : ICMP.Message;
      Valid   : Boolean;
      Body_At : constant Index := Payload'First + ICMP.Header_Size;
   begin
      ICMP.Parse (Payload, Message, Valid);
      if not Valid then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
         return;
      end if;

      case Message.Kind is
         when ICMP.Echo_Request =>

            --  Only a request for this host's own address is answered,
            --  not one sent to a broadcast address (RFC 1122, 3.2.2.6).

            if Item.Link.Has_Address
              and then Destination = Item.Link.Address
            then
               declare
                  Reply  : Octets (Payload'Range) := (others => 0);
                  Result : Net.Links.Send_Result;
               begin
                  ICMP.Put_Echo
                    (Reply, ICMP.Echo_Reply, Message.Identifier,
                     Message.Sequence, Payload (Body_At .. Payload'Last));
                  Item.Link.Send
                    (Now, Source, IPv4.Protocol_ICMP, Reply, Result);
                  if Result in Net.Links.Sent | Net.Links.Held then
                     Item.Stats.Requests_Answered :=
                       Item.Stats.Requests_Answered + 1;
                  end if;
               end;
            end if;

         when ICMP.Echo_Reply =>
            declare
               Host : Natural := 0;
            begin
               if Message.Identifier = Item.Identifier then
                  Net.Echoes.Reply
                    (Item.Echoes, Message.Sequence, Now, Host);
               end if;

               if Host = 0 then
                  Item.Stats.Unmatched := Item.Stats.Unmatched + 1;
               else
                  Item.Stats.Replies := Item.Stats.Replies + 1;
                  Item.Ended := True;
               end if;
            end;

         when ICMP.Destination_Unreachable =>
            declare
               Quoted : Octets renames Payload (Body_At .. Payload'Last);
               Header : IPv4.Header;
               Result : IPv4.Parse_Result;
            begin
               IPv4.Parse_Quoted (Quoted, Header, Result);
               if IPv4."=" (Result, IPv4.Valid) then
                  Item.Stats.Unreachable := Item.Stats.Unreachable + 1;
                  declare
                     Inner : Octets renames
                       Quoted (Quoted'First + Index (Header.Header_Length)
                               .. Quoted'Last);
                  begin
                     if Header.Protocol = IPv4.Protocol_ICMP then
                        Echo_Failed (Item, Inner);
                     else
                        Item.Link.Report_Unreachable
                          (Now, Header.Protocol, Header.Destination, Inner);
                     end if;
                  end;
               else
                  Item.Stats.Malformed := Item.Stats.Malformed + 1;
               end if;
            end;

         when others =>
            null;
      end case;
   end Receive;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item       : in out Pinger;
      Identifier : Unsigned_16)
   is
   begin
      Item.Identifier := Identifier;
      Item.Link.Set_Receiver
        (IPv4.Protocol_ICMP, Item'Unchecked_Access);
   end Start;

   -----------------
   -- Take_Oldest --
   -----------------

   procedure Take_Oldest
     (Item       : in out Pinger;
      Host       : Net.Echoes.Host_Id;
      Result     : out Net.Echoes.Outcome;
      Round_Trip : out Time)
   is
   begin
      Net.Echoes.Take_Oldest (Item.Echoes, Host, Result, Round_Trip);
   end Take_Oldest;

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Pinger;
      Now  : Time)
   is
      Before : constant Time := Net.Echoes.Next_Deadline (Item.Echoes);
   begin
      Net.Echoes.Tick (Item.Echoes, Now);
      if Before <= Now then
         Item.Ended := True;
      end if;
   end Tick;

   -----------------
   -- Unreachable --
   -----------------

   overriding procedure Unreachable
     (Item        : in out Pinger;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      pragma Unreferenced (Now, Destination);
   begin
      Echo_Failed (Item, Payload);
   end Unreachable;

end Net.Pings;
