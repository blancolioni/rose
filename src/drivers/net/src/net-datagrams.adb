with Net.IPv4;

package body Net.Datagrams is

   use Interfaces;

   Ephemeral_Count : constant := Last_Ephemeral - First_Ephemeral + 1;

   function Find
     (Item        : Endpoints;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
      return Endpoint_Id;
   --  The open endpoint with these ports and remote address, or
   --  No_Endpoint.

   function Oldest
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Natural;
   --  The slot of Endpoint's oldest datagram, or 0 if it has none.

   function Port_In_Use
     (Item : Endpoints;
      Port : Port_Number)
      return Boolean;

   procedure Release_Slots
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id);
   --  Free the slots of Endpoint's queued datagrams.

   -------------------
   -- Clear_Arrived --
   -------------------

   procedure Clear_Arrived (Item : in out Endpoints) is
   begin
      Item.Arrived := False;
   end Clear_Arrived;

   -----------
   -- Close --
   -----------

   procedure Close
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id)
   is
   begin
      Release_Slots (Item, Endpoint);
      Item.Table (Endpoint) := (others => <>);
   end Close;

   ------------
   -- Counts --
   ------------

   function Counts (Item : Endpoints) return Statistics is
   begin
      return Item.Stats;
   end Counts;

   ------------------
   -- Empty_Queues --
   ------------------

   procedure Empty_Queues (Item : in out Endpoints) is
   begin
      for Id in Item.Table'Range loop
         if Item.Table (Id).Open then
            Release_Slots (Item, Id);
            Item.Table (Id).Refused := False;
            Item.Table (Id).Arrived := False;
         end if;
      end loop;
      Item.Arrived := False;
   end Empty_Queues;

   ----------
   -- Find --
   ----------

   function Find
     (Item        : Endpoints;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
      return Endpoint_Id
   is
   begin
      for Id in Item.Table'Range loop
         declare
            E : Endpoint renames Item.Table (Id);
         begin
            if E.Open
              and then E.Local_Port = Local_Port
              and then E.Remote = Remote
              and then E.Remote_Port = Remote_Port
            then
               return Id;
            end if;
         end;
      end loop;
      return No_Endpoint;
   end Find;

   -----------------
   -- Has_Arrived --
   -----------------

   function Has_Arrived (Item : Endpoints) return Boolean is
   begin
      return Item.Arrived;
   end Has_Arrived;

   -------------
   -- Is_Open --
   -------------

   function Is_Open
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Boolean
   is
   begin
      return Item.Table (Endpoint).Open;
   end Is_Open;

   --------------
   -- Is_Ready --
   --------------

   function Is_Ready
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Boolean
   is
   begin
      return Item.Table (Endpoint).Refused
        or else Item.Table (Endpoint).Queued > 0;
   end Is_Ready;

   ----------------
   -- Local_Port --
   ----------------

   function Local_Port
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Port_Number
   is
   begin
      return Item.Table (Endpoint).Local_Port;
   end Local_Port;

   ------------
   -- Oldest --
   ------------

   function Oldest
     (Item     : Endpoints;
      Endpoint : Valid_Endpoint_Id)
      return Natural
   is
      Found : Natural := 0;
   begin
      for I in Item.Pool'Range loop
         if Item.Pool (I).Owner = Endpoint
           and then (Found = 0
                     or else Item.Pool (I).Order - Item.Pool (Found).Order
                       > 2 ** 31)
         then
            Found := I;
         end if;
      end loop;
      return Found;
   end Oldest;

   ----------
   -- Open --
   ----------

   procedure Open
     (Item        : in out Endpoints;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Random      : Unsigned_16;
      Endpoint    : out Endpoint_Id)
   is
      Start : constant Natural := Natural (Random) mod Ephemeral_Count;
   begin
      Endpoint := No_Endpoint;
      for Id in Item.Table'Range loop
         if not Item.Table (Id).Open then
            Endpoint := Id;
            exit;
         end if;
      end loop;

      if Endpoint = No_Endpoint then
         return;
      end if;

      --  There are fewer endpoints than ephemeral ports, so one is free.

      for Offset in 0 .. Ephemeral_Count - 1 loop
         declare
            Port : constant Port_Number :=
              Port_Number
                (First_Ephemeral + (Start + Offset) mod Ephemeral_Count);
         begin
            if not Port_In_Use (Item, Port) then
               Item.Table (Endpoint) :=
                 (Open        => True,
                  Remote      => Remote,
                  Remote_Port => Remote_Port,
                  Local_Port  => Port,
                  others      => <>);
               return;
            end if;
         end;
      end loop;

      Endpoint := No_Endpoint;
   end Open;

   -----------------
   -- Port_In_Use --
   -----------------

   function Port_In_Use
     (Item : Endpoints;
      Port : Port_Number)
      return Boolean
   is
   begin
      return (for some E of Item.Table => E.Open and then E.Local_Port = Port);
   end Port_In_Use;

   -------------
   -- Receive --
   -------------

   overriding procedure Receive
     (Item        : in out Endpoints;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      Header : Net.UDP.Header;
      Result : Net.UDP.Parse_Result;
      Id     : Endpoint_Id;
   begin
      Net.UDP.Parse (Payload, Source, Destination, Header, Result);
      if Net.UDP."/=" (Result, Net.UDP.Valid) then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
         return;
      end if;

      --  The port receiver takes what is for its port, from anyone,
      --  broadcasts too: the link has given only what is for this host.

      if Item.Port_Target /= null
        and then Header.Destination_Port = Item.Port
      then
         Item.Port_Target.Receive_Datagram
           (Now, Source, Header.Source_Port,
            Payload (Payload'First + Net.UDP.Header_Size
                     .. Payload'First + Index (Header.Length) - 1));
         return;
      end if;

      --  An endpoint is connected, so a datagram to a broadcast address
      --  is for none of them. One to 127.0.0.0/8 comes from this host
      --  (#1318).

      if not Item.Link.Is_Local (Destination) then
         Item.Stats.Unmatched := Item.Stats.Unmatched + 1;
         return;
      end if;

      Id := Find
        (Item, Source, Header.Source_Port, Header.Destination_Port);
      if Id = No_Endpoint then
         Item.Stats.Unmatched := Item.Stats.Unmatched + 1;
         return;
      end if;

      if Item.Table (Id).Queued = Max_Queued then
         Item.Stats.Dropped := Item.Stats.Dropped + 1;
         return;
      end if;

      for I in Item.Pool'Range loop
         if Item.Pool (I).Owner = No_Endpoint then
            declare
               Size  : constant Index :=
                 Index (Header.Length - Net.UDP.Header_Size);
               First : constant Index :=
                 Payload'First + Net.UDP.Header_Size;
            begin
               Item.Pool (I).Owner := Id;
               Item.Pool (I).Order := Item.Next_Order;
               Item.Pool (I).Size := Size;
               Item.Pool (I).Data (1 .. Size) :=
                 Payload (First .. First + Size - 1);
            end;
            Item.Next_Order := Item.Next_Order + 1;
            Item.Table (Id).Queued := Item.Table (Id).Queued + 1;
            Item.Table (Id).Arrived := True;
            Item.Arrived := True;
            Item.Stats.Received := Item.Stats.Received + 1;
            return;
         end if;
      end loop;

      Item.Stats.Dropped := Item.Stats.Dropped + 1;
   end Receive;

   -------------------
   -- Release_Slots --
   -------------------

   procedure Release_Slots
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id)
   is
   begin
      for S of Item.Pool loop
         if S.Owner = Endpoint then
            S.Owner := No_Endpoint;
         end if;
      end loop;
      Item.Table (Endpoint).Queued := 0;
   end Release_Slots;

   ------------
   -- Reopen --
   ------------

   procedure Reopen
     (Item        : in out Endpoints;
      Endpoint    : Valid_Endpoint_Id;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
   is
   begin
      Item.Table (Endpoint) :=
        (Open        => True,
         Remote      => Remote,
         Remote_Port => Remote_Port,
         Local_Port  => Local_Port,
         others      => <>);
   end Reopen;

   ----------
   -- Send --
   ----------

   procedure Send
     (Item     : in out Endpoints;
      Now      : Time;
      Endpoint : Valid_Endpoint_Id;
      Payload  : Octets;
      Result   : out Net.Links.Send_Result)
   is
      E : Net.Datagrams.Endpoint renames Item.Table (Endpoint);
   begin
      if Payload'Length > Max_Payload_Size then
         Result := Net.Links.Too_Long;
         return;
      end if;

      declare
         Datagram : Octets (1 .. Net.UDP.Header_Size + Payload'Length) :=
           (others => 0);
      begin
         Net.UDP.Put
           (Datagram,
            Source           => Item.Link.Source_For (E.Remote),
            Destination      => E.Remote,
            Source_Port      => E.Local_Port,
            Destination_Port => E.Remote_Port,
            Payload          => Payload);
         Item.Link.Send
           (Now, E.Remote, IPv4.Protocol_UDP, Datagram, Result);
      end;
   end Send;

   -----------------------
   -- Set_Port_Receiver --
   -----------------------

   procedure Set_Port_Receiver
     (Item   : in out Endpoints;
      Port   : Port_Number;
      Target : Port_Receiver_Access)
   is
   begin
      Item.Port := Port;
      Item.Port_Target := Target;
   end Set_Port_Receiver;

   -----------
   -- Start --
   -----------

   procedure Start (Item : in out Endpoints) is
   begin
      Item.Link.Set_Receiver (IPv4.Protocol_UDP, Item'Unchecked_Access);
   end Start;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id;
      Buffer   : out Octets;
      Last     : out Index;
      Result   : out Take_Result)
   is
      E : Net.Datagrams.Endpoint renames Item.Table (Endpoint);
   begin
      Last := Buffer'First - 1;

      if E.Refused then
         E.Refused := False;
         Result := Refused;
         return;
      end if;

      declare
         I : constant Natural := Oldest (Item, Endpoint);
      begin
         if I = 0 then
            Result := Empty;
            return;
         end if;

         declare
            S     : Slot renames Item.Pool (I);
            Count : constant Index := Index'Min (S.Size, Buffer'Length);
         begin
            Buffer (Buffer'First .. Buffer'First + Count - 1) :=
              S.Data (1 .. Count);
            Last := Buffer'First + Count - 1;
            S.Owner := No_Endpoint;
            E.Queued := E.Queued - 1;
            Result := Taken;
         end;
      end;
   end Take;

   ------------------
   -- Take_Arrived --
   ------------------

   procedure Take_Arrived
     (Item     : in out Endpoints;
      Endpoint : Valid_Endpoint_Id;
      Arrived  : out Boolean)
   is
   begin
      Arrived := Item.Table (Endpoint).Open
        and then Item.Table (Endpoint).Arrived;
      Item.Table (Endpoint).Arrived := False;
   end Take_Arrived;

   -----------------
   -- Unreachable --
   -----------------

   overriding procedure Unreachable
     (Item        : in out Endpoints;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      pragma Unreferenced (Now);
   begin
      if Payload'Length < 4 then
         return;
      end if;

      declare
         Ports : constant Net.UDP.Header := Net.UDP.Ports_Of (Payload);
         Id    : constant Endpoint_Id :=
           Find (Item, Destination, Ports.Destination_Port,
                 Ports.Source_Port);
      begin
         if Id /= No_Endpoint then
            Item.Table (Id).Refused := True;
            Item.Table (Id).Arrived := True;
            Item.Arrived := True;
            Item.Stats.Refusals := Item.Stats.Refusals + 1;
         end if;
      end;
   end Unreachable;

end Net.Datagrams;
