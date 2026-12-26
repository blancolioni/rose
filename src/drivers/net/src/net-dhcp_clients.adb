with Net.Addresses;
with Net.IPv4;
with Net.UDP;

package body Net.DHCP_Clients is

   use Interfaces;
   use type Net.DHCP.Message_Kind;

   procedure Back_Off (Item : in out Client);
   --  Double the wait before the next retry, up to Last_Retry.

   procedure Bind
     (Item    : in out Client;
      Now     : Time;
      Source  : IPv4_Address;
      Message : Net.DHCP.Message);
   --  An ACK has come: give the link its address, and keep the lease.

   procedure Discover
     (Item : in out Client;
      Now  : Time);
   --  Start a new transaction with a DISCOVER.

   procedure Expire
     (Item : in out Client;
      Now  : Time);
   --  The lease has ended, or a server refused it: clear the link's
   --  address, and start again.

   procedure Forget_Lease (Item : in out Client);

   procedure Renew_From
     (Item : in out Client;
      Now  : Time);
   --  Start renewing: a new transaction, and a REQUEST to the server.

   procedure Schedule
     (Item  : in out Client;
      Now   : Time;
      Limit : Time);
   --  While renewing or rebinding, send again after half the time left
   --  to Limit, but no sooner than Min_Renewal_Retry, nor after Limit.

   procedure Send_Request
     (Item           : in out Client;
      Now            : Time;
      Kind           : Net.DHCP.Message_Kind;
      Destination    : IPv4_Address;
      Client_Address : IPv4_Address;
      Requested      : IPv4_Address;
      Server_Id      : IPv4_Address);

   procedure Send_Current
     (Item : in out Client;
      Now  : Time);
   --  Send the message of the current stage, again.

   --------------
   -- Back_Off --
   --------------

   procedure Back_Off (Item : in out Client) is
   begin
      Item.Wait := Time'Min (2 * Item.Wait, Last_Retry);
   end Back_Off;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Item    : in out Client;
      Now     : Time;
      Source  : IPv4_Address;
      Message : Net.DHCP.Message)
   is
      Length : Prefix_Length := 24;
      Valid  : Boolean := False;
      Lease  : constant Unsigned_32 :=
        (if Message.Lease_Time = 0 then Default_Lease
         else Message.Lease_Time);
   begin
      if Message.Your_Address = Any_Address
        or else Addresses.Is_Loopback (Message.Your_Address)
      then
         Item.Stats.Ignored := Item.Stats.Ignored + 1;
         return;
      end if;

      if Message.Has_Mask then
         Addresses.Prefix_Of (Message.Mask, Length, Valid);
         if not Valid then
            Length := 24;
         end if;
      end if;

      if not Item.Link.Has_Address
        or else Item.Link.Address /= Message.Your_Address
        or else Item.Link.Prefix /= Length
        or else Item.Link.Gateway /= Message.Router
      then
         Item.Link.Set_Address (Message.Your_Address, Length, Message.Router);
      end if;

      Item.Lease_Server :=
        (if Message.Server_Id /= Any_Address then Message.Server_Id
         else Source);
      Item.Name_Servers := Message.Name_Servers;
      Item.Name_Count := Message.Name_Server_Count;
      Item.Time_Servers := Message.Time_Servers;
      Item.Time_Count := Message.Time_Server_Count;

      if Lease = Net.DHCP.Infinite then
         Item.Renew_At := Time'Last;
         Item.Rebind_At := Time'Last;
         Item.Expire_At := Time'Last;
      else
         declare
            Total  : constant Time := Time (Lease) * 1_000;
            Renew  : constant Time :=
              (if Message.Renewal_Time /= 0
                 and then Message.Renewal_Time < Lease
               then Time (Message.Renewal_Time) * 1_000
               else Total / 2);
            Rebind : constant Time :=
              (if Message.Rebinding_Time /= 0
                 and then Message.Rebinding_Time < Lease
               then Time (Message.Rebinding_Time) * 1_000
               else Total * 7 / 8);
         begin
            Item.Renew_At := Now + Time'Min (Renew, Rebind);
            Item.Rebind_At := Now + Rebind;
            Item.Expire_At := Now + Total;
         end;
      end if;

      Item.Current := Bound;
      Item.Deadline := Item.Renew_At;
      Item.Stats.Leases := Item.Stats.Leases + 1;
   end Bind;

   ------------
   -- Counts --
   ------------

   function Counts (Item : Client) return Statistics is
   begin
      return Item.Stats;
   end Counts;

   -------------------
   -- Current_State --
   -------------------

   function Current_State (Item : Client) return State is
   begin
      return Item.Current;
   end Current_State;

   --------------
   -- Discover --
   --------------

   procedure Discover
     (Item : in out Client;
      Now  : Time)
   is
   begin
      Item.Current := Selecting;
      Item.Xid := Item.Random.all;
      Item.Wait := First_Retry;
      Item.Requests := 0;
      Item.Offered := Any_Address;
      Item.Offer_Server := Any_Address;
      Send_Current (Item, Now);
      Item.Deadline := Now + Item.Wait;
   end Discover;

   ------------
   -- Expire --
   ------------

   procedure Expire
     (Item : in out Client;
      Now  : Time)
   is
   begin
      Forget_Lease (Item);
      if Item.Link.Has_Address then
         Item.Link.Clear_Address;
      end if;
      Discover (Item, Now);
   end Expire;

   ------------------
   -- Forget_Lease --
   ------------------

   procedure Forget_Lease (Item : in out Client) is
   begin
      Item.Lease_Server := Any_Address;
      Item.Name_Count := 0;
      Item.Name_Servers := (others => Any_Address);
      Item.Time_Count := 0;
      Item.Time_Servers := (others => Any_Address);
      Item.Renew_At := Time'Last;
      Item.Rebind_At := Time'Last;
      Item.Expire_At := Time'Last;
   end Forget_Lease;

   -----------------
   -- Name_Server --
   -----------------

   function Name_Server
     (Item  : Client;
      Index : Positive)
      return IPv4_Address
   is
   begin
      return Item.Name_Servers (Index);
   end Name_Server;

   -----------------------
   -- Name_Server_Count --
   -----------------------

   function Name_Server_Count (Item : Client) return Natural is
   begin
      return Item.Name_Count;
   end Name_Server_Count;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Client) return Time is
   begin
      return (if Item.Current = Stopped then Time'Last else Item.Deadline);
   end Next_Deadline;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Item              : in out Client;
      Random            : not null Random_Function;
      Stream            : not null access
        Ada.Streams.Root_Stream_Type'Class;
      With_Time_Servers : Boolean := True)
   is
   begin
      Item.Random := Random;
      State'Read (Stream, Item.Current);
      Interfaces.Unsigned_32'Read (Stream, Item.Xid);
      Time'Read (Stream, Item.Deadline);
      Time'Read (Stream, Item.Wait);
      Natural'Read (Stream, Item.Requests);
      IPv4_Address'Read (Stream, Item.Offered);
      IPv4_Address'Read (Stream, Item.Offer_Server);
      IPv4_Address'Read (Stream, Item.Lease_Server);
      Time'Read (Stream, Item.Renew_At);
      Time'Read (Stream, Item.Rebind_At);
      Time'Read (Stream, Item.Expire_At);
      Net.DHCP.Address_Array'Read (Stream, Item.Name_Servers);
      Natural'Read (Stream, Item.Name_Count);
      if With_Time_Servers then
         Net.DHCP.Address_Array'Read (Stream, Item.Time_Servers);
         Natural'Read (Stream, Item.Time_Count);
      else
         Item.Time_Servers := (others => Any_Address);
         Item.Time_Count := 0;
      end if;
   end Read_State;

   ----------------------
   -- Receive_Datagram --
   ----------------------

   overriding procedure Receive_Datagram
     (Item        : in out Client;
      Now         : Time;
      Source      : IPv4_Address;
      Source_Port : Net.Datagrams.Port_Number;
      Payload     : Octets)
   is
      Message : Net.DHCP.Message;
      Valid   : Boolean;
   begin
      Net.DHCP.Parse (Payload, Message, Valid);

      if Source_Port /= Net.DHCP.Server_Port
        or else not Valid
        or else Message.Xid /= Item.Xid
        or else Message.Client_MAC /= Item.Link.MAC
      then
         Item.Stats.Ignored := Item.Stats.Ignored + 1;
         return;
      end if;

      case Item.Current is
         when Selecting =>
            if Message.Kind = Net.DHCP.Offer
              and then Message.Your_Address /= Any_Address
              and then Message.Server_Id /= Any_Address
            then
               Item.Offered := Message.Your_Address;
               Item.Offer_Server := Message.Server_Id;
               Item.Current := Requesting;
               Item.Requests := 1;
               Item.Wait := First_Retry;
               Send_Current (Item, Now);
               Item.Deadline := Now + Item.Wait;
            else
               Item.Stats.Ignored := Item.Stats.Ignored + 1;
            end if;

         when Requesting | Rebooting | Renewing | Rebinding =>
            if Message.Kind = Net.DHCP.Ack then
               Bind (Item, Now, Source, Message);
            elsif Message.Kind = Net.DHCP.Nak then
               Item.Stats.Naks := Item.Stats.Naks + 1;
               Expire (Item, Now);
            else
               Item.Stats.Ignored := Item.Stats.Ignored + 1;
            end if;

         when Stopped | Bound =>
            Item.Stats.Ignored := Item.Stats.Ignored + 1;
      end case;
   end Receive_Datagram;

   -----------
   -- Renew --
   -----------

   procedure Renew
     (Item : in out Client;
      Now  : Time)
   is
   begin
      if Item.Current in Bound | Renewing | Rebinding then
         Renew_From (Item, Now);
      else
         Forget_Lease (Item);
         Discover (Item, Now);
      end if;
   end Renew;

   ----------------
   -- Renew_From --
   ----------------

   procedure Renew_From
     (Item : in out Client;
      Now  : Time)
   is
   begin
      Item.Current := Renewing;
      Item.Xid := Item.Random.all;
      Send_Current (Item, Now);
      Schedule (Item, Now, Item.Rebind_At);
   end Renew_From;

   --------------
   -- Restored --
   --------------

   procedure Restored
     (Item : in out Client;
      Now  : Time)
   is
   begin
      if Item.Current = Stopped then
         return;
      end if;

      Forget_Lease (Item);

      if Item.Link.Has_Address then
         Item.Current := Rebooting;
         Item.Xid := Item.Random.all;
         Item.Wait := First_Retry;
         Item.Requests := 1;
         Send_Current (Item, Now);
         Item.Deadline := Now + Item.Wait;
      else
         Discover (Item, Now);
      end if;
   end Restored;

   --------------
   -- Schedule --
   --------------

   procedure Schedule
     (Item  : in out Client;
      Now   : Time;
      Limit : Time)
   is
   begin
      if Limit = Time'Last then
         Item.Deadline := Time'Last;
      elsif Limit <= Now then
         Item.Deadline := Now;
      else
         Item.Deadline :=
           Now + Time'Min (Limit - Now,
                           Time'Max (Min_Renewal_Retry, (Limit - Now) / 2));
      end if;
   end Schedule;

   ------------------
   -- Send_Current --
   ------------------

   procedure Send_Current
     (Item : in out Client;
      Now  : Time)
   is
   begin
      case Item.Current is
         when Stopped | Bound =>
            null;
         when Selecting =>
            Send_Request
              (Item, Now, Net.DHCP.Discover, Broadcast_Address,
               Any_Address, Any_Address, Any_Address);
         when Requesting =>
            Send_Request
              (Item, Now, Net.DHCP.Request, Broadcast_Address,
               Any_Address, Item.Offered, Item.Offer_Server);
         when Rebooting =>
            Send_Request
              (Item, Now, Net.DHCP.Request, Broadcast_Address,
               Any_Address, Item.Link.Address, Any_Address);
         when Renewing =>
            Send_Request
              (Item, Now, Net.DHCP.Request,
               (if Item.Lease_Server /= Any_Address then Item.Lease_Server
                else Broadcast_Address),
               Item.Link.Address, Any_Address, Any_Address);
         when Rebinding =>
            Send_Request
              (Item, Now, Net.DHCP.Request, Broadcast_Address,
               Item.Link.Address, Any_Address, Any_Address);
      end case;
   end Send_Current;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request
     (Item           : in out Client;
      Now            : Time;
      Kind           : Net.DHCP.Message_Kind;
      Destination    : IPv4_Address;
      Client_Address : IPv4_Address;
      Requested      : IPv4_Address;
      Server_Id      : IPv4_Address)
   is
      Message  : Octets (1 .. Net.DHCP.Message_Size) := (others => 0);
      Datagram : Octets (1 .. Net.UDP.Header_Size + Net.DHCP.Message_Size)
        := (others => 0);
      Result   : Net.Links.Send_Result;
   begin
      Net.DHCP.Put_Request
        (Message, Kind, Item.Xid, Item.Link.MAC, Client_Address,
         Requested, Server_Id);
      Net.UDP.Put
        (Datagram,
         Source           => Item.Link.Source_For (Destination),
         Destination      => Destination,
         Source_Port      => Net.DHCP.Client_Port,
         Destination_Port => Net.DHCP.Server_Port,
         Payload          => Message);
      Item.Link.Send
        (Now, Destination, IPv4.Protocol_UDP, Datagram, Result);

      --  A message that can't be sent now is sent again with the next
      --  retry, as one lost on the wire would be.

      if Result in Net.Links.Sent | Net.Links.Held then
         Item.Stats.Sent := Item.Stats.Sent + 1;
      end if;
   end Send_Request;

   ------------
   -- Server --
   ------------

   function Server (Item : Client) return IPv4_Address is
   begin
      return Item.Lease_Server;
   end Server;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item   : in out Client;
      Now    : Time;
      Random : not null Random_Function)
   is
   begin
      Item.Random := Random;
      Forget_Lease (Item);
      if Item.Link.Has_Address then
         Item.Link.Clear_Address;
      end if;
      Discover (Item, Now);
   end Start;

   ----------
   -- Stop --
   ----------

   procedure Stop (Item : in out Client) is
   begin
      Item.Current := Stopped;
      Item.Deadline := Time'Last;
      Forget_Lease (Item);
   end Stop;

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Client;
      Now  : Time)
   is
   begin
      if Item.Current = Stopped or else Now < Item.Deadline then
         return;
      end if;

      case Item.Current is
         when Stopped =>
            null;

         when Selecting =>
            Back_Off (Item);
            Send_Current (Item, Now);
            Item.Deadline := Now + Item.Wait;

         when Requesting | Rebooting =>
            if Item.Requests >= Max_Requests then
               Expire (Item, Now);
            else
               Item.Requests := Item.Requests + 1;
               Back_Off (Item);
               Send_Current (Item, Now);
               Item.Deadline := Now + Item.Wait;
            end if;

         when Bound =>
            Renew_From (Item, Now);

         when Renewing =>
            if Now >= Item.Expire_At then
               Item.Stats.Expired := Item.Stats.Expired + 1;
               Expire (Item, Now);
            elsif Now >= Item.Rebind_At then
               Item.Current := Rebinding;
               Send_Current (Item, Now);
               Schedule (Item, Now, Item.Expire_At);
            else
               Send_Current (Item, Now);
               Schedule (Item, Now, Item.Rebind_At);
            end if;

         when Rebinding =>
            if Now >= Item.Expire_At then
               Item.Stats.Expired := Item.Stats.Expired + 1;
               Expire (Item, Now);
            else
               Send_Current (Item, Now);
               Schedule (Item, Now, Item.Expire_At);
            end if;
      end case;
   end Tick;

   -----------------
   -- Time_Server --
   -----------------

   function Time_Server
     (Item  : Client;
      Index : Positive)
      return IPv4_Address
   is
   begin
      return Item.Time_Servers (Index);
   end Time_Server;

   -----------------------
   -- Time_Server_Count --
   -----------------------

   function Time_Server_Count (Item : Client) return Natural is
   begin
      return Item.Time_Count;
   end Time_Server_Count;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Item   : Client;
      Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      State'Write (Stream, Item.Current);
      Interfaces.Unsigned_32'Write (Stream, Item.Xid);
      Time'Write (Stream, Item.Deadline);
      Time'Write (Stream, Item.Wait);
      Natural'Write (Stream, Item.Requests);
      IPv4_Address'Write (Stream, Item.Offered);
      IPv4_Address'Write (Stream, Item.Offer_Server);
      IPv4_Address'Write (Stream, Item.Lease_Server);
      Time'Write (Stream, Item.Renew_At);
      Time'Write (Stream, Item.Rebind_At);
      Time'Write (Stream, Item.Expire_At);
      Net.DHCP.Address_Array'Write (Stream, Item.Name_Servers);
      Natural'Write (Stream, Item.Name_Count);
      Net.DHCP.Address_Array'Write (Stream, Item.Time_Servers);
      Natural'Write (Stream, Item.Time_Count);
   end Write_State;

end Net.DHCP_Clients;
