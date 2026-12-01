with Net.Addresses;
with Net.ARP;

package body Net.Links is

   use Interfaces;

   function Allocate (Item : in out Link) return Natural;
   --  A free entry, or, if there is none, the reachable entry that would
   --  be forgotten first, made free. 0 if every entry is static or being
   --  asked for.

   function Find
     (Item    : Link;
      Address : IPv4_Address)
      return Natural;
   --  The entry for Address, or 0 if there is none.

   procedure Dispatch
     (Item   : in out Link;
      Now    : Time;
      Header : IPv4.Header;
      Data   : Octets);
   --  Give the payload of the packet Data, whose header is Header, to its
   --  protocol's receiver.

   function For_Us
     (Item        : Link;
      Destination : IPv4_Address)
      return Boolean;
   --  Whether a packet for Destination is for this host: its address, or
   --  a broadcast.

   procedure Give_Up
     (Item : in out Link;
      Now  : Time;
      Slot : Positive);
   --  Free the entry at Slot, whose neighbour never answered, and tell the
   --  receiver of the packet it held, if it held one.

   procedure Learn
     (Item    : in out Link;
      Now     : Time;
      Address : IPv4_Address;
      MAC     : MAC_Address;
      Create  : Boolean);
   --  ARP has said that Address is at MAC: update its entry, or make one
   --  if Create, as RFC 826 says, and send the packet it held.

   procedure Receive_ARP
     (Item : in out Link;
      Now  : Time;
      Data : Octets);

   procedure Receive_IPv4
     (Item : in out Link;
      Now  : Time;
      Data : Octets);

   procedure Send_Ethernet
     (Item        : in out Link;
      Destination : MAC_Address;
      Ether_Type  : Unsigned_16;
      Payload     : Octets)
     with Pre => Payload'Length <= Ethernet.Max_Payload_Size;
   --  Send Payload in a frame from this link, padded to the shortest
   --  frame.

   procedure Send_Held
     (Item : in out Link;
      Slot : Positive);
   --  Send the packet held at Slot, whose address is known now.

   procedure Send_Request
     (Item   : in out Link;
      Target : IPv4_Address);
   --  Broadcast an ARP request for Target.

   ----------------
   -- Add_Static --
   ----------------

   procedure Add_Static
     (Item    : in out Link;
      Address : IPv4_Address;
      MAC     : MAC_Address)
   is
      Slot : Natural := Find (Item, Address);
   begin
      if Slot = 0 then
         Slot := Allocate (Item);
         if Slot = 0 then
            return;
         end if;
         Item.Table (Slot).Held_Size := 0;
      end if;

      Item.Table (Slot).State := Static;
      Item.Table (Slot).Address := Address;
      Item.Table (Slot).MAC := MAC;
      Item.Table (Slot).Requests := 0;
      if Item.Table (Slot).Held_Size > 0 then
         Send_Held (Item, Slot);
      end if;
   end Add_Static;

   -------------
   -- Address --
   -------------

   function Address (Item : Link) return IPv4_Address is
   begin
      return Item.Own_Address;
   end Address;

   --------------
   -- Allocate --
   --------------

   function Allocate (Item : in out Link) return Natural is
      Oldest : Natural := 0;
   begin
      for I in Item.Table'Range loop
         case Item.Table (I).State is
            when Free =>
               return I;
            when Reachable =>
               if Oldest = 0
                 or else Item.Table (I).Deadline
                   < Item.Table (Oldest).Deadline
               then
                  Oldest := I;
               end if;
            when Asking | Static =>
               null;
         end case;
      end loop;

      if Oldest /= 0 then
         Item.Table (Oldest).State := Free;
         Item.Table (Oldest).Held_Size := 0;
      end if;
      return Oldest;
   end Allocate;

   -------------------
   -- Clear_Address --
   -------------------

   procedure Clear_Address (Item : in out Link) is
   begin
      Item.Configured := False;
      Item.Own_Address := Any_Address;
      Item.Length := 0;
      Item.Router := Any_Address;
      Forget_Neighbours (Item);
   end Clear_Address;

   ------------
   -- Counts --
   ------------

   function Counts (Item : Link) return Statistics is
   begin
      return Item.Stats;
   end Counts;

   --------------------
   -- Deliver_Looped --
   --------------------

   procedure Deliver_Looped
     (Item : in out Link;
      Now  : Time)
   is
      use type IPv4.Parse_Result;
      Budget : Natural := 2 * Loop_Size;
   begin
      while Item.Loop_Count > 0 and then Budget > 0 loop
         declare
            Size   : constant Index := Item.Looped (Item.Loop_First).Size;
            Packet : constant Octets (1 .. Size) :=
              Item.Looped (Item.Loop_First).Data (1 .. Size);
            Header : IPv4.Header;
            Result : IPv4.Parse_Result;
         begin
            Item.Loop_First := Item.Loop_First + 1;
            Item.Loop_Count := Item.Loop_Count - 1;
            Budget := Budget - 1;
            Item.Stats.Looped := Item.Stats.Looped + 1;

            IPv4.Parse (Packet, Header, Result);
            if Result = IPv4.Valid then
               Dispatch (Item, Now, Header, Packet);
            else
               Item.Stats.Malformed := Item.Stats.Malformed + 1;
            end if;
         end;
      end loop;
   end Deliver_Looped;

   --------------
   -- Dispatch --
   --------------

   procedure Dispatch
     (Item   : in out Link;
      Now    : Time;
      Header : IPv4.Header;
      Data   : Octets)
   is
   begin
      if Item.Receivers (Header.Protocol) = null then
         Item.Stats.No_Receiver := Item.Stats.No_Receiver + 1;
      else
         Item.Receivers (Header.Protocol).Receive
           (Now         => Now,
            Source      => Header.Source,
            Destination => Header.Destination,
            Payload     =>
              Data (Data'First + Index (Header.Header_Length)
                    .. Data'First + Index (Header.Total_Length) - 1));
      end if;
   end Dispatch;

   ----------
   -- Find --
   ----------

   function Find
     (Item    : Link;
      Address : IPv4_Address)
      return Natural
   is
   begin
      for I in Item.Table'Range loop
         if Item.Table (I).State /= Free
           and then Item.Table (I).Address = Address
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   ------------
   -- For_Us --
   ------------

   function For_Us
     (Item        : Link;
      Destination : IPv4_Address)
      return Boolean
   is
   begin
      return Destination = Broadcast_Address
        or else (Item.Configured
                 and then (Destination = Item.Own_Address
                           or else Destination
                             = Addresses.Subnet_Broadcast
                                 (Item.Own_Address, Item.Length)));
   end For_Us;

   -----------------------
   -- Forget_Neighbours --
   -----------------------

   procedure Forget_Neighbours (Item : in out Link) is
   begin
      for E of Item.Table loop
         if E.State /= Static then
            E.State := Free;
            E.Held_Size := 0;
         end if;
      end loop;
      Item.Loop_Count := 0;
   end Forget_Neighbours;

   -------------
   -- Gateway --
   -------------

   function Gateway (Item : Link) return IPv4_Address is
   begin
      return Item.Router;
   end Gateway;

   -------------
   -- Give_Up --
   -------------

   procedure Give_Up
     (Item : in out Link;
      Now  : Time;
      Slot : Positive)
   is
      Size   : constant Index := Item.Table (Slot).Held_Size;
      Packet : constant Octets (1 .. Size) :=
        Item.Table (Slot).Held (1 .. Size);
   begin
      Item.Table (Slot).State := Free;
      Item.Table (Slot).Held_Size := 0;
      Item.Stats.Unanswered := Item.Stats.Unanswered + 1;

      if Size >= IPv4.Min_Header_Size then
         declare
            Target : constant Receiver_Access := Item.Receivers (Packet (10));
         begin
            if Target /= null then
               Target.Unreachable
                 (Now         => Now,
                  Destination => Get_IPv4 (Packet, 17),
                  Payload     => Packet (IPv4.Min_Header_Size + 1 .. Size));
            end if;
         end;
      end if;
   end Give_Up;

   -----------------
   -- Has_Address --
   -----------------

   function Has_Address (Item : Link) return Boolean is
   begin
      return Item.Configured;
   end Has_Address;

   ----------------
   -- Has_Looped --
   ----------------

   function Has_Looped (Item : Link) return Boolean is
   begin
      return Item.Loop_Count > 0;
   end Has_Looped;

   --------------
   -- Is_Local --
   --------------

   function Is_Local
     (Item        : Link;
      Destination : IPv4_Address)
      return Boolean
   is
   begin
      return Addresses.Is_Loopback (Destination)
        or else (Item.Configured and then Destination = Item.Own_Address);
   end Is_Local;

   -----------
   -- Learn --
   -----------

   procedure Learn
     (Item    : in out Link;
      Now     : Time;
      Address : IPv4_Address;
      MAC     : MAC_Address;
      Create  : Boolean)
   is
      Slot : Natural := Find (Item, Address);
   begin
      if Slot = 0 then
         if not Create then
            return;
         end if;
         Slot := Allocate (Item);
         if Slot = 0 then
            return;
         end if;
         Item.Table (Slot).Address := Address;
         Item.Table (Slot).Held_Size := 0;
      elsif Item.Table (Slot).State = Static then
         return;
      end if;

      Item.Table (Slot).State := Reachable;
      Item.Table (Slot).MAC := MAC;
      Item.Table (Slot).Deadline := Now + Reachable_Time;
      Item.Table (Slot).Requests := 0;
      if Item.Table (Slot).Held_Size > 0 then
         Send_Held (Item, Slot);
      end if;
   end Learn;

   ------------
   -- Lookup --
   ------------

   procedure Lookup
     (Item    : Link;
      Address : IPv4_Address;
      MAC     : out MAC_Address;
      Found   : out Boolean)
   is
      Slot : constant Natural := Find (Item, Address);
   begin
      Found := Slot /= 0
        and then Item.Table (Slot).State in Reachable | Static;
      MAC := (if Found then Item.Table (Slot).MAC else 0);
   end Lookup;

   ---------
   -- MAC --
   ---------

   function MAC (Item : Link) return MAC_Address is
   begin
      return Item.Own_MAC;
   end MAC;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Link) return Time is
      Result : Time := Time'Last;
   begin
      for E of Item.Table loop
         if E.State in Asking | Reachable and then E.Deadline < Result then
            Result := E.Deadline;
         end if;
      end loop;
      return Result;
   end Next_Deadline;

   ------------
   -- Prefix --
   ------------

   function Prefix (Item : Link) return Prefix_Length is
   begin
      return Item.Length;
   end Prefix;

   -----------
   -- Probe --
   -----------

   procedure Probe
     (Item    : in out Link;
      Now     : Time;
      Address : IPv4_Address)
   is
      Slot : Natural;
   begin
      if not Item.Configured or else Find (Item, Address) /= 0 then
         return;
      end if;

      Slot := Allocate (Item);
      if Slot = 0 then
         return;
      end if;

      Item.Table (Slot).State := Asking;
      Item.Table (Slot).Address := Address;
      Item.Table (Slot).MAC := 0;
      Item.Table (Slot).Requests := 1;
      Item.Table (Slot).Deadline := Now + Request_Period;
      Item.Table (Slot).Held_Size := 0;
      Send_Request (Item, Address);
   end Probe;

   -----------------
   -- Receive_ARP --
   -----------------

   procedure Receive_ARP
     (Item : in out Link;
      Now  : Time;
      Data : Octets)
   is
      Packet : ARP.Packet;
      Valid  : Boolean;
   begin
      ARP.Parse (Data, Packet, Valid);
      if not Valid then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
         return;
      end if;

      declare
         For_Me : constant Boolean :=
           Item.Configured and then Packet.Target_IP = Item.Own_Address;
      begin
         --  A probe, from 0.0.0.0, says nothing about its sender's
         --  address, and neither does a broadcast sender.

         if Packet.Sender_IP /= Any_Address
           and then Packet.Sender_MAC /= Broadcast_MAC
         then
            Learn (Item, Now, Packet.Sender_IP, Packet.Sender_MAC,
                   Create => For_Me);
         end if;

         if For_Me and then Packet.Operation = ARP.Request then
            declare
               Answer : Octets (1 .. ARP.Packet_Size) := (others => 0);
            begin
               ARP.Put
                 (Answer,
                  (Operation  => ARP.Reply,
                   Sender_MAC => Item.Own_MAC,
                   Sender_IP  => Item.Own_Address,
                   Target_MAC => Packet.Sender_MAC,
                   Target_IP  => Packet.Sender_IP));
               Send_Ethernet
                 (Item, Packet.Sender_MAC, Ethernet.Type_ARP, Answer);
            end;
         end if;
      end;
   end Receive_ARP;

   -------------------
   -- Receive_Frame --
   -------------------

   procedure Receive_Frame
     (Item  : in out Link;
      Now   : Time;
      Frame : Octets)
   is
      Header : Ethernet.Header;
      Valid  : Boolean;
   begin
      Item.Stats.Frames_Received := Item.Stats.Frames_Received + 1;
      Ethernet.Parse (Frame, Header, Valid);

      if not Valid then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
         return;
      elsif Header.Destination /= Item.Own_MAC
        and then Header.Destination /= Broadcast_MAC
      then
         Item.Stats.Not_For_Us := Item.Stats.Not_For_Us + 1;
         return;
      end if;

      declare
         Payload : Octets renames
           Frame (Frame'First + Ethernet.Header_Size .. Frame'Last);
      begin
         case Header.Ether_Type is
            when Ethernet.Type_ARP =>
               Receive_ARP (Item, Now, Payload);
            when Ethernet.Type_IPv4 =>
               Receive_IPv4 (Item, Now, Payload);
            when others =>
               Item.Stats.Unknown_Type := Item.Stats.Unknown_Type + 1;
         end case;
      end;
   end Receive_Frame;

   ------------------
   -- Receive_IPv4 --
   ------------------

   procedure Receive_IPv4
     (Item : in out Link;
      Now  : Time;
      Data : Octets)
   is
      use type IPv4.Parse_Result;
      Header : IPv4.Header;
      Result : IPv4.Parse_Result;
   begin
      IPv4.Parse (Data, Header, Result);

      if Result /= IPv4.Valid then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
      elsif Addresses.Is_Loopback (Header.Source)
        or else Addresses.Is_Loopback (Header.Destination)
      then
         Item.Stats.Martians := Item.Stats.Martians + 1;
      elsif IPv4.Is_Fragment (Header) then
         Item.Stats.Fragments := Item.Stats.Fragments + 1;
      elsif not For_Us (Item, Header.Destination) then
         Item.Stats.Not_For_Us := Item.Stats.Not_For_Us + 1;
      else
         Dispatch (Item, Now, Header, Data);
      end if;
   end Receive_IPv4;

   ------------------------
   -- Report_Unreachable --
   ------------------------

   procedure Report_Unreachable
     (Item        : in out Link;
      Now         : Time;
      Protocol    : Octet;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      Target : constant Receiver_Access := Item.Receivers (Protocol);
   begin
      if Target /= null then
         Target.Unreachable (Now, Destination, Payload);
      end if;
   end Report_Unreachable;

   ----------
   -- Send --
   ----------

   procedure Send
     (Item        : in out Link;
      Now         : Time;
      Destination : IPv4_Address;
      Protocol    : Octet;
      Payload     : Octets;
      Result      : out Send_Result)
   is
      Hop       : IPv4_Address := Any_Address;
      Broadcast : Boolean := False;
   begin
      if Payload'Length > Max_Payload_Size then
         Result := Too_Long;
         return;
      elsif Is_Local (Item, Destination) then
         if Item.Loop_Count = Loop_Size then
            Result := Busy;
            return;
         end if;

         declare
            Size : constant Index := IPv4.Min_Header_Size + Payload'Length;
            Slot : Looped_Packet renames
              Item.Looped (Item.Loop_First + Loop_Index (Item.Loop_Count));
         begin
            Slot.Data (1 .. Size) := (others => 0);
            IPv4.Put
              (Data           => Slot.Data (1 .. Size),
               Source         => Source_For (Item, Destination),
               Destination    => Destination,
               Protocol       => Protocol,
               Identification => Item.Next_Id,
               Payload_Length => Payload'Length);
            Item.Next_Id := Item.Next_Id + 1;
            Slot.Data (IPv4.Min_Header_Size + 1 .. Size) := Payload;
            Slot.Size := Size;
            Item.Loop_Count := Item.Loop_Count + 1;
         end;

         Result := Sent;
         return;
      elsif Destination = Broadcast_Address then
         Broadcast := True;
      elsif not Item.Configured then
         Result := No_Address;
         return;
      elsif Destination
        = Addresses.Subnet_Broadcast (Item.Own_Address, Item.Length)
      then
         Broadcast := True;
      elsif Addresses.On_Link (Destination, Item.Own_Address, Item.Length)
      then
         Hop := Destination;
      elsif Item.Router /= Any_Address then
         Hop := Item.Router;
      else
         Result := No_Route;
         return;
      end if;

      declare
         Size   : constant Index := IPv4.Min_Header_Size + Payload'Length;
         Packet : Octets (1 .. Size) := (others => 0);
         Slot   : Natural;
      begin
         IPv4.Put
           (Data           => Packet,
            Source         => Item.Own_Address,
            Destination    => Destination,
            Protocol       => Protocol,
            Identification => Item.Next_Id,
            Payload_Length => Payload'Length);
         Item.Next_Id := Item.Next_Id + 1;
         Packet (IPv4.Min_Header_Size + 1 .. Size) := Payload;

         if Broadcast then
            Send_Ethernet (Item, Broadcast_MAC, Ethernet.Type_IPv4, Packet);
            Result := Sent;
            return;
         end if;

         Slot := Find (Item, Hop);

         if Slot /= 0
           and then Item.Table (Slot).State in Reachable | Static
         then
            Send_Ethernet
              (Item, Item.Table (Slot).MAC, Ethernet.Type_IPv4, Packet);
            Result := Sent;
         elsif Slot /= 0 then
            if Item.Table (Slot).Held_Size > 0 then
               Result := Busy;
            else
               Item.Table (Slot).Held (1 .. Size) := Packet;
               Item.Table (Slot).Held_Size := Size;
               Result := Held;
            end if;
         else
            Slot := Allocate (Item);
            if Slot = 0 then
               Result := Busy;
               return;
            end if;

            Item.Table (Slot).State := Asking;
            Item.Table (Slot).Address := Hop;
            Item.Table (Slot).MAC := 0;
            Item.Table (Slot).Requests := 1;
            Item.Table (Slot).Deadline := Now + Request_Period;
            Item.Table (Slot).Held (1 .. Size) := Packet;
            Item.Table (Slot).Held_Size := Size;
            Send_Request (Item, Hop);
            Result := Held;
         end if;
      end;
   end Send;

   -------------------
   -- Send_Ethernet --
   -------------------

   procedure Send_Ethernet
     (Item        : in out Link;
      Destination : MAC_Address;
      Ether_Type  : Unsigned_16;
      Payload     : Octets)
   is
      Length : constant Index :=
        Index'Max (Ethernet.Min_Frame_Size,
                   Ethernet.Header_Size + Payload'Length);
      Frame  : Octets (1 .. Length) := (others => 0);
   begin
      Ethernet.Put
        (Frame,
         (Destination => Destination,
          Source      => Item.Own_MAC,
          Ether_Type  => Ether_Type));
      Frame (Ethernet.Header_Size + 1
             .. Ethernet.Header_Size + Payload'Length) := Payload;
      Item.Device.Send_Frame (Frame);
      Item.Stats.Frames_Sent := Item.Stats.Frames_Sent + 1;
   end Send_Ethernet;

   ---------------
   -- Send_Held --
   ---------------

   procedure Send_Held
     (Item : in out Link;
      Slot : Positive)
   is
      Size   : constant Index := Item.Table (Slot).Held_Size;
      Packet : constant Octets (1 .. Size) :=
        Item.Table (Slot).Held (1 .. Size);
   begin
      Item.Table (Slot).Held_Size := 0;
      Send_Ethernet
        (Item, Item.Table (Slot).MAC, Ethernet.Type_IPv4, Packet);
   end Send_Held;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request
     (Item   : in out Link;
      Target : IPv4_Address)
   is
      Request : Octets (1 .. ARP.Packet_Size) := (others => 0);
   begin
      ARP.Put
        (Request,
         (Operation  => ARP.Request,
          Sender_MAC => Item.Own_MAC,
          Sender_IP  => Item.Own_Address,
          Target_MAC => 0,
          Target_IP  => Target));
      Send_Ethernet (Item, Broadcast_MAC, Ethernet.Type_ARP, Request);
   end Send_Request;

   -----------------
   -- Set_Address --
   -----------------

   procedure Set_Address
     (Item    : in out Link;
      Address : IPv4_Address;
      Length  : Prefix_Length;
      Gateway : IPv4_Address)
   is
   begin
      Item.Configured := True;
      Item.Own_Address := Address;
      Item.Length := Length;
      Item.Router := Gateway;
      Forget_Neighbours (Item);
   end Set_Address;

   ------------------
   -- Set_Receiver --
   ------------------

   procedure Set_Receiver
     (Item     : in out Link;
      Protocol : Octet;
      Target   : Receiver_Access)
   is
   begin
      Item.Receivers (Protocol) := Target;
   end Set_Receiver;

   ----------------
   -- Source_For --
   ----------------

   function Source_For
     (Item        : Link;
      Destination : IPv4_Address)
      return IPv4_Address
   is
   begin
      if Addresses.Is_Loopback (Destination) then
         return Destination;
      elsif Item.Configured then
         return Item.Own_Address;
      else
         return Any_Address;
      end if;
   end Source_For;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item : in out Link;
      MAC  : MAC_Address)
   is
   begin
      Item.Own_MAC := MAC;
   end Start;

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Link;
      Now  : Time)
   is
   begin
      for I in Item.Table'Range loop
         if Item.Table (I).State = Asking
           and then Now >= Item.Table (I).Deadline
         then
            if Item.Table (I).Requests < Max_Requests then
               Item.Table (I).Requests := Item.Table (I).Requests + 1;
               Item.Table (I).Deadline := Now + Request_Period;
               Send_Request (Item, Item.Table (I).Address);
            else
               Give_Up (Item, Now, I);
            end if;
         elsif Item.Table (I).State = Reachable
           and then Now >= Item.Table (I).Deadline
         then
            Item.Table (I).State := Free;
         end if;
      end loop;
   end Tick;

end Net.Links;
