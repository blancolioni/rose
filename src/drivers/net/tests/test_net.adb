with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;                 use Interfaces;

with Net;                        use Net;
with Net.Addresses;
with Net.ARP;
with Net.Checksums;
with Net.Datagrams;
with Net.DHCP;
with Net.DHCP_Clients;
with Net.Echoes;
with Net.Ethernet;
with Net.ICMP;
with Net.IPv4;
with Net.Links;
with Net.Pings;
with Net.TCP;
with Net.UDP;

procedure Test_Net is

   --  The tests of the network server's protocol code (#296), run on the
   --  host. Each check is reported, and the exit status is 1 if any
   --  failed.

   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Net.IPv4.Parse_Result;
   use type Net.Links.Counter;
   use type Net.Links.Send_Result;
   use type Net.Echoes.Outcome;
   use type Net.Pings.Counter;
   use type Net.TCP.Control_Bits;
   use type Net.TCP.Parse_Result;
   use type Net.UDP.Parse_Result;
   use type Net.Datagrams.Counter;
   use type Net.Datagrams.Endpoint_Id;
   use type Net.Datagrams.Take_Result;
   use type Net.DHCP.Message_Kind;
   use type Net.DHCP_Clients.State;
   use type Net.DHCP_Clients.Counter;

   type Time_Array is array (Positive range <>) of Time;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   --  A card that keeps the last frame it was given.

   type Recorder is limited new Net.Links.Frame_Device with
      record
         Sent      : Natural := 0;
         Last      : Octets (1 .. Net.Ethernet.Max_Frame_Size) :=
                       (others => 0);
         Last_Size : Index := 0;
      end record;

   overriding procedure Send_Frame
     (Device : in out Recorder;
      Frame  : Octets);

   --  A protocol that keeps the last packet it was given.

   type Catcher is limited new Net.Links.Receiver with
      record
         Received          : Natural := 0;
         Source            : IPv4_Address := 0;
         Destination       : IPv4_Address := 0;
         Payload           : Octets (1 .. 1500) := (others => 0);
         Size              : Index := 0;
         Unreachable_Count : Natural := 0;
         Unreachable_To    : IPv4_Address := 0;
         Unreachable_Size  : Index := 0;
      end record;

   overriding procedure Receive
     (Item        : in out Catcher;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets);

   overriding procedure Unreachable
     (Item        : in out Catcher;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets);

   Our_MAC     : constant MAC_Address := 16#52_54_00_12_34_56#;
   Gateway_MAC : constant MAC_Address := 16#52_55_0A_00_02_02#;
   Other_MAC   : constant MAC_Address := 16#52_54_00_AB_CD_EF#;
   Our_IP      : constant IPv4_Address := 16#0A_00_02_0F#;  --  10.0.2.15
   Gateway_IP  : constant IPv4_Address := 16#0A_00_02_02#;  --  10.0.2.2
   Other_IP    : constant IPv4_Address := 16#0A_00_02_03#;  --  10.0.2.3
   Remote_IP   : constant IPv4_Address := 16#08_08_08_08#;  --  8.8.8.8

   function ARP_Frame
     (Operation   : Unsigned_16;
      Destination : MAC_Address;
      Sender_MAC  : MAC_Address;
      Sender_IP   : IPv4_Address;
      Target_MAC  : MAC_Address;
      Target_IP   : IPv4_Address)
      return Octets;
   --  A frame from Sender_MAC to Destination with an ARP packet.

   procedure Check (Name : String; Ok : Boolean);

   function IPv4_Frame
     (Destination_MAC : MAC_Address;
      Source          : IPv4_Address;
      Destination     : IPv4_Address;
      Protocol        : Octet;
      Payload         : Octets)
      return Octets;
   --  A frame from Gateway_MAC to Destination_MAC with an IPv4 packet.

   function Last_Frame (Device : Recorder'Class) return Octets;

   procedure Test_Addresses;
   procedure Test_ARP;
   procedure Test_Checksums;
   procedure Test_Datagrams;
   procedure Test_DHCP;
   procedure Test_DHCP_Client;
   procedure Test_Echoes;
   procedure Test_Ethernet;
   procedure Test_ICMP;
   procedure Test_IPv4;
   procedure Test_Link;
   procedure Test_Loopback;
   procedure Test_Pings;
   procedure Test_TCP;
   procedure Test_UDP;

   ---------------
   -- ARP_Frame --
   ---------------

   function ARP_Frame
     (Operation   : Unsigned_16;
      Destination : MAC_Address;
      Sender_MAC  : MAC_Address;
      Sender_IP   : IPv4_Address;
      Target_MAC  : MAC_Address;
      Target_IP   : IPv4_Address)
      return Octets
   is
      Frame : Octets (1 .. Net.Ethernet.Min_Frame_Size) := (others => 0);
   begin
      Net.Ethernet.Put
        (Frame, (Destination, Sender_MAC, Net.Ethernet.Type_ARP));
      Net.ARP.Put
        (Frame (15 .. Frame'Last),
         (Operation, Sender_MAC, Sender_IP, Target_MAC, Target_IP));
      return Frame;
   end ARP_Frame;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   ----------------
   -- IPv4_Frame --
   ----------------

   function IPv4_Frame
     (Destination_MAC : MAC_Address;
      Source          : IPv4_Address;
      Destination     : IPv4_Address;
      Protocol        : Octet;
      Payload         : Octets)
      return Octets
   is
      Size  : constant Index := 14 + 20 + Payload'Length;
      Frame : Octets (1 .. Index'Max (Size, 60)) := (others => 0);
   begin
      Net.Ethernet.Put
        (Frame, (Destination_MAC, Gateway_MAC, Net.Ethernet.Type_IPv4));
      Net.IPv4.Put
        (Frame (15 .. Frame'Last), Source, Destination, Protocol, 7,
         Payload'Length);
      Frame (35 .. Size) := Payload;
      return Frame;
   end IPv4_Frame;

   ----------------
   -- Last_Frame --
   ----------------

   function Last_Frame (Device : Recorder'Class) return Octets is
   begin
      return Device.Last (1 .. Device.Last_Size);
   end Last_Frame;

   -------------
   -- Receive --
   -------------

   overriding procedure Receive
     (Item        : in out Catcher;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      pragma Unreferenced (Now);
   begin
      Item.Received := Item.Received + 1;
      Item.Source := Source;
      Item.Destination := Destination;
      Item.Size := Payload'Length;
      Item.Payload (1 .. Payload'Length) := Payload;
   end Receive;

   ----------------
   -- Send_Frame --
   ----------------

   overriding procedure Send_Frame
     (Device : in out Recorder;
      Frame  : Octets)
   is
   begin
      Device.Sent := Device.Sent + 1;
      Device.Last_Size := Frame'Length;
      Device.Last (1 .. Frame'Length) := Frame;
   end Send_Frame;

   --------------------
   -- Test_Addresses --
   --------------------

   procedure Test_Addresses is
      use Net.Addresses;

      procedure Parses (Text : String; Expected : IPv4_Address);
      procedure Refused (Text : String);

      ------------
      -- Parses --
      ------------

      procedure Parses (Text : String; Expected : IPv4_Address) is
         Address : IPv4_Address;
         Valid   : Boolean;
      begin
         Parse (Text, Address, Valid);
         Check ("parse """ & Text & """", Valid and then Address = Expected);
      end Parses;

      -------------
      -- Refused --
      -------------

      procedure Refused (Text : String) is
         Address : IPv4_Address;
         Valid   : Boolean;
      begin
         Parse (Text, Address, Valid);
         Check ("refuse """ & Text & """", not Valid and then Address = 0);
      end Refused;

   begin
      Check ("image of 10.0.2.15", Image (Our_IP) = "10.0.2.15");
      Check ("image of 0.0.0.0", Image (Any_Address) = "0.0.0.0");
      Check ("image of 255.255.255.255",
             Image (Broadcast_Address) = "255.255.255.255");
      Check ("image of a MAC address",
             Image (Gateway_MAC) = "52:55:0a:00:02:02");

      Parses ("10.0.2.15", Our_IP);
      Parses ("0.0.0.0", 0);
      Parses ("255.255.255.255", Broadcast_Address);
      Parses ("192.168.100.1", 16#C0_A8_64_01#);
      Refused ("");
      Refused ("10.0.2");
      Refused ("10.0.2.15.");
      Refused ("10.0.2.15.1");
      Refused (".10.0.2");
      Refused ("10..2.15");
      Refused ("256.0.0.1");
      Refused ("010.0.2.15");
      Refused ("10.0.2.1500");
      Refused ("a.b.c.d");
      Refused (" 10.0.2.15");
      Refused ("10.0.2.15 ");

      Check ("mask /0", Mask (0) = 0);
      Check ("mask /8", Mask (8) = 16#FF00_0000#);
      Check ("mask /24", Mask (24) = 16#FFFF_FF00#);
      Check ("mask /32", Mask (32) = Broadcast_Address);
      Check ("10.0.2.3 is on 10.0.2.15/24",
             On_Link (Other_IP, Our_IP, 24));
      Check ("8.8.8.8 is not on 10.0.2.15/24",
             not On_Link (Remote_IP, Our_IP, 24));
      Check ("everything is on a /0", On_Link (Remote_IP, Our_IP, 0));
      Check ("broadcast of 10.0.2.15/24",
             Subnet_Broadcast (Our_IP, 24) = 16#0A_00_02_FF#);
   end Test_Addresses;

   --------------
   -- Test_ARP --
   --------------

   procedure Test_ARP is
      --  The request that QEMU's gateway sends for 10.0.2.15.

      Request : constant Octets (1 .. Net.ARP.Packet_Size) :=
        (16#00#, 16#01#, 16#08#, 16#00#, 16#06#, 16#04#, 16#00#, 16#01#,
         16#52#, 16#55#, 16#0A#, 16#00#, 16#02#, 16#02#,
         16#0A#, 16#00#, 16#02#, 16#02#,
         16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#,
         16#0A#, 16#00#, 16#02#, 16#0F#);
      Packet  : Net.ARP.Packet;
      Valid   : Boolean;
      Written : Octets (1 .. Net.ARP.Packet_Size) := (others => 0);
   begin
      Net.ARP.Parse (Request, Packet, Valid);
      Check ("parse an ARP request",
             Valid
             and then Packet.Operation = Net.ARP.Request
             and then Packet.Sender_MAC = Gateway_MAC
             and then Packet.Sender_IP = Gateway_IP
             and then Packet.Target_MAC = 0
             and then Packet.Target_IP = Our_IP);

      Net.ARP.Put (Written, Packet);
      Check ("write it back", Written = Request);

      Net.ARP.Parse (Request (1 .. 27), Packet, Valid);
      Check ("refuse a short packet", not Valid);

      declare
         Changed : Octets := Request;
      begin
         Changed (2) := 6;
         Net.ARP.Parse (Changed, Packet, Valid);
         Check ("refuse another hardware type", not Valid);
         Changed := Request;
         Changed (4) := 16#DD#;
         Net.ARP.Parse (Changed, Packet, Valid);
         Check ("refuse another protocol", not Valid);
         Changed := Request;
         Changed (5) := 8;
         Net.ARP.Parse (Changed, Packet, Valid);
         Check ("refuse another address length", not Valid);
         Changed := Request;
         Changed (8) := 3;
         Net.ARP.Parse (Changed, Packet, Valid);
         Check ("refuse another operation", not Valid);
      end;
   end Test_ARP;

   --------------------
   -- Test_Checksums --
   --------------------

   procedure Test_Checksums is
      use Net.Checksums;

      --  The header from Wikipedia's "Internet checksum" article, with
      --  its checksum, 16#B861#, at bytes 11 and 12.

      Header : Octets (1 .. 20) :=
        (16#45#, 16#00#, 16#00#, 16#73#, 16#00#, 16#00#, 16#40#, 16#00#,
         16#40#, 16#11#, 16#B8#, 16#61#, 16#C0#, 16#A8#, 16#00#, 16#01#,
         16#C0#, 16#A8#, 16#00#, 16#C7#);
   begin
      Check ("a header with its checksum sums to 0", Checksum (Header) = 0);
      Header (11 .. 12) := (0, 0);
      Check ("the checksum of a header", Checksum (Header) = 16#B861#);
      Check ("a sum in two parts",
             Finish (Add (Add (Empty, Header (1 .. 8)), Header (9 .. 20)))
               = 16#B861#);
      Check ("odd lengths end with a zero byte",
             Checksum ((16#12#, 16#34#, 16#56#))
               = Checksum ((16#12#, 16#34#, 16#56#, 16#00#)));
      Check ("nothing sums to 16#FFFF#",
             Checksum (Header (1 .. 0)) = 16#FFFF#);
   end Test_Checksums;

   --------------------
   -- Test_Datagrams --
   --------------------

   procedure Test_Datagrams is
      Device : aliased Recorder;
      L      : aliased Net.Links.Link (Device'Access);
      D      : Net.Datagrams.Endpoints (L'Access);
      P      : Net.Pings.Pinger (L'Access);
      A, B, C : Net.Datagrams.Endpoint_Id;
      Sent   : Net.Links.Send_Result;
      Took   : Net.Datagrams.Take_Result;
      Buffer : Octets (1 .. 16);
      Last   : Index;
      Ready  : Boolean;

      DNS : constant Net.UDP.Port_Number := 53;

      function UDP_Frame
        (Source      : IPv4_Address;
         Source_Port : Net.UDP.Port_Number;
         Local_Port  : Net.UDP.Port_Number;
         Payload     : Octets)
         return Octets;
      --  A frame to us with a datagram from Source and Source_Port.

      ---------------
      -- UDP_Frame --
      ---------------

      function UDP_Frame
        (Source      : IPv4_Address;
         Source_Port : Net.UDP.Port_Number;
         Local_Port  : Net.UDP.Port_Number;
         Payload     : Octets)
         return Octets
      is
         Datagram : Octets (1 .. Net.UDP.Header_Size + Payload'Length) :=
                      (others => 0);
      begin
         Net.UDP.Put
           (Datagram, Source, Our_IP, Source_Port, Local_Port, Payload);
         return IPv4_Frame
           (Our_MAC, Source, Our_IP, Net.IPv4.Protocol_UDP, Datagram);
      end UDP_Frame;

   begin
      L.Start (Our_MAC);
      L.Set_Address (Our_IP, 24, Gateway_IP);
      L.Add_Static (Gateway_IP, Gateway_MAC);
      L.Add_Static (Other_IP, Other_MAC);
      D.Start;
      P.Start (16#BEEF#);

      --  Ports.

      D.Open (Other_IP, DNS, 0, A);
      Check ("open an endpoint at the first ephemeral port",
             A /= Net.Datagrams.No_Endpoint
             and then D.Local_Port (A) = Net.Datagrams.First_Ephemeral);
      D.Open (Other_IP, DNS, 0, B);
      Check ("a second endpoint has the next port",
             B /= Net.Datagrams.No_Endpoint and then B /= A
             and then D.Local_Port (B) = Net.Datagrams.First_Ephemeral + 1);
      D.Close (B);
      Check ("a closed endpoint", not D.Is_Open (B));
      D.Open (Other_IP, DNS, 16#3FFF#, B);
      Check ("the random start can be the last port",
             D.Local_Port (B) = Net.Datagrams.Last_Ephemeral);
      D.Open (Other_IP, DNS, 16#3FFF#, C);
      Check ("the search wraps round, past the ports in use",
             D.Local_Port (C) = Net.Datagrams.First_Ephemeral + 1);
      D.Close (B);
      D.Close (C);
      D.Open (Other_IP, DNS, 7, B);
      Check ("the random start chooses the port",
             D.Local_Port (B) = Net.Datagrams.First_Ephemeral + 7);
      D.Close (B);

      declare
         Ids : array (1 .. Net.Datagrams.Max_Endpoints)
           of Net.Datagrams.Endpoint_Id := (others => 0);
         Full : Net.Datagrams.Endpoint_Id;
      begin
         Ids (1) := A;
         for I in 2 .. Ids'Last loop
            D.Open (Gateway_IP, 7, 0, Ids (I));
         end loop;
         Check ("every endpoint has its own port",
                (for all I in Ids'Range =>
                   Ids (I) /= Net.Datagrams.No_Endpoint
                   and then
                     (for all J in Ids'Range =>
                        I = J
                        or else D.Local_Port (Ids (I))
                          /= D.Local_Port (Ids (J)))));
         D.Open (Gateway_IP, 7, 0, Full);
         Check ("no more than Max_Endpoints",
                Full = Net.Datagrams.No_Endpoint);
         for I in 2 .. Ids'Last loop
            D.Close (Ids (I));
         end loop;
      end;

      --  Sending.

      Device.Sent := 0;
      D.Send (10, A, (1, 2, 3), Sent);
      declare
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.IPv4.Header;
         Parsed : Net.IPv4.Parse_Result;
         UDP    : Net.UDP.Header;
         Result : Net.UDP.Parse_Result;
      begin
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Header, Parsed);
         Net.UDP.Parse
           (Frame (35 .. 14 + Index (Header.Total_Length)),
            Header.Source, Header.Destination, UDP, Result);
         Check ("send a datagram",
                Sent = Net.Links.Sent and then Device.Sent = 1
                and then Header.Protocol = Net.IPv4.Protocol_UDP
                and then Header.Destination = Other_IP
                and then Result = Net.UDP.Valid
                and then UDP.Source_Port = D.Local_Port (A)
                and then UDP.Destination_Port = DNS
                and then UDP.Length = 11
                and then Frame (43 .. 45) = (1, 2, 3));
      end;

      declare
         Long : constant Octets (1 .. Net.Datagrams.Max_Payload_Size + 1) :=
                  (others => 0);
      begin
         Device.Sent := 0;
         D.Send (11, A, Long, Sent);
         Check ("a datagram too long for a frame",
                Sent = Net.Links.Too_Long and then Device.Sent = 0);
         D.Send (12, A, Long (2 .. Long'Last), Sent);
         Check ("but one that just fits is sent",
                Sent = Net.Links.Sent and then Device.Sent = 1);
      end;

      --  Receiving.

      D.Take (A, Buffer, Last, Took);
      Check ("nothing to take", Took = Net.Datagrams.Empty
             and then Last = Buffer'First - 1
             and then not D.Is_Ready (A));

      D.Clear_Arrived;
      L.Receive_Frame (20, UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                      (4, 5)));
      D.Take_Arrived (A, Ready);
      Check ("a datagram arrives", D.Has_Arrived and then Ready
             and then D.Is_Ready (A) and then D.Counts.Received = 1);
      D.Take_Arrived (A, Ready);
      Check ("and is reported once", not Ready);

      L.Receive_Frame (21, UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                      (6, 7, 8)));
      D.Take (A, Buffer, Last, Took);
      Check ("take the oldest first",
             Took = Net.Datagrams.Taken and then Last = 2
             and then Buffer (1 .. 2) = (4, 5));
      D.Take (A, Buffer (1 .. 2), Last, Took);
      Check ("a datagram is cut short to the buffer",
             Took = Net.Datagrams.Taken and then Last = 2
             and then Buffer (1 .. 2) = (6, 7) and then not D.Is_Ready (A));

      L.Receive_Frame (22, UDP_Frame (Gateway_IP, DNS, D.Local_Port (A),
                                      (1 => 9)));
      L.Receive_Frame (23, UDP_Frame (Other_IP, 54, D.Local_Port (A),
                                      (1 => 9)));
      L.Receive_Frame (24, UDP_Frame (Other_IP, DNS, D.Local_Port (A) + 1,
                                      (1 => 9)));
      Check ("datagrams from another host or port, or to another port, "
             & "match nothing",
             not D.Is_Ready (A) and then D.Counts.Unmatched = 3);

      declare
         Frame : Octets := UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                      (1, 2, 3, 4));
      begin
         Frame (43) := Frame (43) xor 1;
         L.Receive_Frame (25, Frame);
         Check ("a datagram with a bad checksum is dropped",
                not D.Is_Ready (A) and then D.Counts.Malformed = 1);
      end;

      for I in 1 .. Net.Datagrams.Max_Queued + 1 loop
         L.Receive_Frame (30, UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                         (1 => Octet (I))));
      end loop;
      Check ("a full queue drops what comes next",
             D.Counts.Dropped = 1);
      for I in 1 .. Net.Datagrams.Max_Queued loop
         D.Take (A, Buffer, Last, Took);
      end loop;
      Check ("the queue keeps its order",
             Took = Net.Datagrams.Taken
             and then Buffer (1) = Octet (Net.Datagrams.Max_Queued));

      --  A destination unreachable refuses the endpoint, once.

      declare
         Datagram : Octets (1 .. 8) := (others => 0);
         Message  : Octets (1 .. 8 + 20 + 8) := (others => 0);
      begin
         Net.UDP.Put
           (Datagram, Our_IP, Other_IP, D.Local_Port (A), DNS,
            (1 .. 0 => 0));
         Message (1) := Net.ICMP.Destination_Unreachable;
         Message (2) := 3;
         Net.IPv4.Put
           (Message (9 .. 28), Our_IP, Other_IP, Net.IPv4.Protocol_UDP,
            1, 8);
         Message (29 .. 36) := Datagram;
         Net.Put_16 (Message, 3, Net.Checksums.Checksum (Message));

         D.Clear_Arrived;
         L.Receive_Frame
           (40, IPv4_Frame (Our_MAC, Other_IP, Our_IP,
                            Net.IPv4.Protocol_ICMP, Message));
         D.Take_Arrived (A, Ready);
         Check ("port unreachable reaches the endpoint",
                Ready and then D.Is_Ready (A)
                and then D.Counts.Refusals = 1);
         D.Take (A, Buffer, Last, Took);
         Check ("and refuses it", Took = Net.Datagrams.Refused);
         D.Take (A, Buffer, Last, Took);
         Check ("once", Took = Net.Datagrams.Empty);
      end;

      --  A restore empties the queues and keeps the endpoints.

      L.Receive_Frame (50, UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                      (1 => 1)));
      D.Empty_Queues;
      Check ("a restore empties the queue",
             D.Is_Open (A) and then not D.Is_Ready (A)
             and then not D.Has_Arrived);

      --  Closing frees the endpoint's buffers.

      L.Receive_Frame (51, UDP_Frame (Other_IP, DNS, D.Local_Port (A),
                                      (1 => 1)));
      D.Close (A);
      L.Receive_Frame (52, UDP_Frame (Other_IP, DNS,
                                      Net.Datagrams.First_Ephemeral,
                                      (1 => 1)));
      Check ("nothing reaches a closed endpoint",
             D.Counts.Unmatched = 4);
      D.Open (Other_IP, DNS, 0, A);
      Check ("its port can be given again, with an empty queue",
             D.Local_Port (A) = Net.Datagrams.First_Ephemeral
             and then not D.Is_Ready (A));
   end Test_Datagrams;

   ---------------
   -- Test_DHCP --
   ---------------

   procedure Test_DHCP is
      use Net.DHCP;
      Data  : Octets (1 .. Message_Size) := (others => 0);
      Item  : Message;
      Valid : Boolean;
      Reply : Octets (1 .. 300) := (others => 0);
      Last  : Index := 240;

      procedure Add (Code : Octet; Value : Octets);
      --  Add option Code to Reply.

      function Option_At (Code : Octet) return Index;
      --  Where option Code's length is in Data, or 0.

      ---------
      -- Add --
      ---------

      procedure Add (Code : Octet; Value : Octets) is
      begin
         Reply (Last + 1) := Code;
         Reply (Last + 2) := Octet (Value'Length);
         Reply (Last + 3 .. Last + 2 + Value'Length) := Value;
         Last := Last + 2 + Value'Length;
      end Add;

      ---------------
      -- Option_At --
      ---------------

      function Option_At (Code : Octet) return Index is
         I : Index := 241;
      begin
         while I < Data'Last and then Data (I) /= 255 loop
            if Data (I) = Code then
               return I + 1;
            end if;
            I := I + 2 + Index (Data (I + 1));
         end loop;
         return 0;
      end Option_At;

   begin
      Put_Request (Data, Discover, 16#1234_5678#, Our_MAC, 0, 0, 0);
      Check ("a DISCOVER's fixed fields",
             Data (1) = 1 and then Data (2) = 1 and then Data (3) = 6
             and then Get_32 (Data, 5) = 16#1234_5678#
             and then Get_16 (Data, 11) = 16#8000#
             and then Get_MAC (Data, 29) = Our_MAC
             and then Get_32 (Data, 237) = 16#6382_5363#);
      Check ("its message type, and no address or server",
             Option_At (53) /= 0 and then Data (Option_At (53) + 1) = 1
             and then Option_At (50) = 0 and then Option_At (54) = 0
             and then Option_At (55) /= 0);

      Put_Request (Data, Request, 7, Our_MAC, 0, Our_IP, Gateway_IP);
      Check ("a REQUEST for an offer",
             Data (Option_At (53) + 1) = 3
             and then Get_IPv4 (Data, Option_At (50) + 1) = Our_IP
             and then Get_IPv4 (Data, Option_At (54) + 1) = Gateway_IP);

      Put_Request (Data, Request, 7, Our_MAC, Our_IP, 0, 0);
      Check ("a renewal has ciaddr, and no broadcast flag",
             Get_IPv4 (Data, 13) = Our_IP and then Get_16 (Data, 11) = 0
             and then Option_At (50) = 0);

      --  A reply, written by hand.

      Reply (1) := 2;
      Reply (2) := 1;
      Reply (3) := 6;
      Put_32 (Reply, 5, 99);
      Put_IPv4 (Reply, 17, Our_IP);
      Put_MAC (Reply, 29, Our_MAC);
      Put_32 (Reply, 237, 16#6382_5363#);
      Add (53, (1 => 5));
      Add (54, (10, 0, 2, 2));
      Add (51, (0, 1, 16#51#, 16#80#));
      Add (1, (255, 255, 255, 0));
      Add (3, (10, 0, 2, 2, 10, 0, 2, 9));
      Add (6, (10, 0, 2, 3, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3,
               4, 4, 4, 4));
      Reply (Last + 1) := 0;
      Reply (Last + 2) := 255;

      Parse (Reply, Item, Valid);
      Check ("parse an ACK",
             Valid and then Item.Kind = Ack and then Item.Xid = 99
             and then Item.Your_Address = Our_IP
             and then Item.Client_MAC = Our_MAC
             and then Item.Server_Id = Gateway_IP
             and then Item.Lease_Time = 86_400
             and then Item.Has_Mask and then Item.Mask = 16#FFFF_FF00#
             and then Item.Router = Gateway_IP);
      Check ("its first four name servers",
             Item.Name_Server_Count = 4
             and then Item.Name_Servers (1) = Other_IP
             and then Item.Name_Servers (4) = 16#03_03_03_03#);

      Parse (Reply (1 .. Last), Item, Valid);
      Check ("options may end with the data", Valid);

      Parse (Reply (1 .. Last - 1), Item, Valid);
      Check ("an option that runs past the data", not Valid);

      declare
         Copy : Octets := Reply;
      begin
         Copy (1) := 1;
         Parse (Copy, Item, Valid);
         Check ("a BOOTREQUEST isn't a reply", not Valid);
         Copy := Reply;
         Copy (240) := 0;
         Parse (Copy, Item, Valid);
         Check ("a bad cookie", not Valid);
         Copy := Reply;
         Copy (242) := 2;
         Parse (Copy, Item, Valid);
         Check ("a message type of the wrong length", not Valid);
         Copy := Reply;
         Copy (241) := 0;
         Copy (242) := 0;
         Copy (243) := 0;
         Parse (Copy, Item, Valid);
         Check ("no message type", not Valid);
      end;
      Parse (Reply (1 .. 200), Item, Valid);
      Check ("too short", not Valid);

      declare
         Length : Prefix_Length;
         Ok     : Boolean;
      begin
         Net.Addresses.Prefix_Of (16#FFFF_FF00#, Length, Ok);
         Check ("the prefix of 255.255.255.0", Ok and then Length = 24);
         Net.Addresses.Prefix_Of (0, Length, Ok);
         Check ("the prefix of 0.0.0.0", Ok and then Length = 0);
         Net.Addresses.Prefix_Of (16#FF00_FF00#, Length, Ok);
         Check ("a mask with a hole", not Ok);
      end;
   end Test_DHCP;

   ----------------------
   -- Test_DHCP_Client --
   ----------------------

   procedure Test_DHCP_Client is
      Device : aliased Recorder;
      L      : aliased Net.Links.Link (Device'Access);
      D      : Net.Datagrams.Endpoints (L'Access);
      C      : aliased Net.DHCP_Clients.Client (L'Access);

      Next_Xid : Unsigned_32 := 16#1000#;

      function Random return Unsigned_32;

      type Sent_Message is
         record
            To        : IPv4_Address := 0;
            From      : IPv4_Address := 0;
            Kind      : Octet := 0;
            Xid       : Unsigned_32 := 0;
            Ciaddr    : IPv4_Address := 0;
            Requested : IPv4_Address := 0;
            Server    : IPv4_Address := 0;
         end record;

      function Last_Sent return Sent_Message;
      --  The DHCP message in the last frame that the link sent.

      procedure Answer
        (Now   : Time;
         Kind  : Octet;
         Xid   : Unsigned_32;
         Yours : IPv4_Address;
         Lease : Unsigned_32 := 86_400;
         MAC   : MAC_Address := Our_MAC);
      --  Send the client a reply from QEMU's server, 10.0.2.2, as a
      --  broadcast, with the mask, router and name server QEMU gives.

      ------------
      -- Answer --
      ------------

      procedure Answer
        (Now   : Time;
         Kind  : Octet;
         Xid   : Unsigned_32;
         Yours : IPv4_Address;
         Lease : Unsigned_32 := 86_400;
         MAC   : MAC_Address := Our_MAC)
      is
         Reply    : Octets (1 .. 280) := (others => 0);
         Datagram : Octets (1 .. 288) := (others => 0);
      begin
         Reply (1 .. 3) := (2, 1, 6);
         Put_32 (Reply, 5, Xid);
         Put_IPv4 (Reply, 17, Yours);
         Put_MAC (Reply, 29, MAC);
         Put_32 (Reply, 237, 16#6382_5363#);
         Reply (241 .. 243) := (53, 1, Kind);
         Reply (244 .. 249) := (54, 4, 10, 0, 2, 2);
         Reply (250 .. 251) := (51, 4);
         Put_32 (Reply, 252, Lease);
         Reply (256 .. 261) := (1, 4, 255, 255, 255, 0);
         Reply (262 .. 267) := (3, 4, 10, 0, 2, 2);
         Reply (268 .. 273) := (6, 4, 10, 0, 2, 3);
         Reply (274) := 255;
         Net.UDP.Put
           (Datagram, Gateway_IP, Broadcast_Address, 67, 68, Reply);
         L.Receive_Frame
           (Now, IPv4_Frame (Our_MAC, Gateway_IP, Broadcast_Address,
                             Net.IPv4.Protocol_UDP, Datagram));
      end Answer;

      ---------------
      -- Last_Sent --
      ---------------

      function Last_Sent return Sent_Message is
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.IPv4.Header;
         Parsed : Net.IPv4.Parse_Result;
         Result : Sent_Message;
         I      : Index := 14 + 20 + 8 + 241;
      begin
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Header, Parsed);
         Result.To := Header.Destination;
         Result.From := Header.Source;
         Result.Xid := Get_32 (Frame, 14 + 20 + 8 + 5);
         Result.Ciaddr := Get_IPv4 (Frame, 14 + 20 + 8 + 13);
         while I < Frame'Last and then Frame (I) /= 255 loop
            case Frame (I) is
               when 53 =>
                  Result.Kind := Frame (I + 2);
               when 50 =>
                  Result.Requested := Get_IPv4 (Frame, I + 2);
               when 54 =>
                  Result.Server := Get_IPv4 (Frame, I + 2);
               when others =>
                  null;
            end case;
            I := I + 2 + Index (Frame (I + 1));
         end loop;
         return Result;
      end Last_Sent;

      ------------
      -- Random --
      ------------

      function Random return Unsigned_32 is
      begin
         Next_Xid := Next_Xid + 1;
         return Next_Xid;
      end Random;

      M     : Sent_Message;
      Xid   : Unsigned_32;
      Lease : constant Time := 86_400_000;

   begin
      L.Start (Our_MAC);
      D.Start;
      D.Set_Port_Receiver (68, C'Unchecked_Access);

      --  The whole exchange.

      C.Start (0, Random'Unrestricted_Access);
      M := Last_Sent;
      Check ("start with a DISCOVER, broadcast from 0.0.0.0",
             C.Current_State = Net.DHCP_Clients.Selecting
             and then M.Kind = 1 and then M.To = Broadcast_Address
             and then M.From = Any_Address
             and then C.Next_Deadline = 4_000);
      Xid := M.Xid;

      Answer (10, 2, Xid + 1, Our_IP);
      Check ("an offer for another transaction is ignored",
             C.Current_State = Net.DHCP_Clients.Selecting
             and then C.Counts.Ignored = 1);
      Answer (10, 2, Xid, Our_IP, MAC => Other_MAC);
      Check ("and one for another card",
             C.Current_State = Net.DHCP_Clients.Selecting
             and then C.Counts.Ignored = 2);

      Answer (20, 2, Xid, Our_IP);
      M := Last_Sent;
      Check ("an offer brings a REQUEST for it",
             C.Current_State = Net.DHCP_Clients.Requesting
             and then M.Kind = 3 and then M.Xid = Xid
             and then M.Requested = Our_IP and then M.Server = Gateway_IP
             and then M.To = Broadcast_Address);

      Answer (30, 5, Xid, Our_IP);
      Check ("the ACK binds the lease",
             C.Current_State = Net.DHCP_Clients.Bound
             and then L.Has_Address and then L.Address = Our_IP
             and then L.Prefix = 24 and then L.Gateway = Gateway_IP
             and then C.Server = Gateway_IP
             and then C.Name_Server_Count = 1
             and then C.Name_Server (1) = Other_IP);
      Check ("and renews at half the lease",
             C.Next_Deadline = 30 + Lease / 2);

      --  Renewing, by unicast to the server, once its address is known.

      L.Add_Static (Gateway_IP, Gateway_MAC);
      Device.Sent := 0;
      C.Tick (30 + Lease / 2 - 1);
      Check ("nothing before the renewal time", Device.Sent = 0);
      C.Tick (30 + Lease / 2);
      M := Last_Sent;
      Check ("renew with the server, from the lease's address",
             C.Current_State = Net.DHCP_Clients.Renewing
             and then M.Kind = 3 and then M.To = Gateway_IP
             and then M.From = Our_IP and then M.Ciaddr = Our_IP
             and then M.Requested = Any_Address);
      Answer (30 + Lease / 2 + 5, 5, M.Xid, Our_IP);
      Check ("the ACK extends the lease",
             C.Current_State = Net.DHCP_Clients.Bound
             and then C.Next_Deadline = 35 + Lease
             and then C.Counts.Leases = 2);

      --  No answer: rebind, then lose the lease.

      declare
         Start : constant Time := 35 + Lease / 2;
      begin
         C.Tick (35 + Lease);
         Check ("renewing again",
                C.Current_State = Net.DHCP_Clients.Renewing);
         C.Tick (Start + Lease * 7 / 8);
         M := Last_Sent;
         Check ("rebind by broadcast at seven eighths",
                C.Current_State = Net.DHCP_Clients.Rebinding
                and then M.To = Broadcast_Address
                and then M.Ciaddr = Our_IP);
         C.Tick (Start + Lease);
         M := Last_Sent;
         Check ("the lease expires: no address, and a new DISCOVER",
                C.Current_State = Net.DHCP_Clients.Selecting
                and then not L.Has_Address and then M.Kind = 1
                and then C.Counts.Expired = 1
                and then C.Name_Server_Count = 0);
      end;

      --  Retries back off.

      declare
         Now : Time := 1_000_000_000;
      begin
         C.Start (Now, Random'Unrestricted_Access);
         for Wait of Time_Array'(4_000, 8_000, 16_000, 32_000, 64_000,
                                 64_000)
         loop
            Check ("a retry after" & Time'Image (Wait),
                   C.Next_Deadline = Now + Wait);
            Now := Now + Wait;
            C.Tick (Now);
         end loop;
      end;

      --  A REQUEST with no ACK gives up after Max_Requests, and a NAK
      --  starts again.

      declare
         Now : constant Time := 2_000_000_000;
      begin
         C.Start (Now, Random'Unrestricted_Access);
         Answer (Now, 2, Last_Sent.Xid, Our_IP);
         for I in 1 .. Net.DHCP_Clients.Max_Requests - 1 loop
            C.Tick (C.Next_Deadline);
         end loop;
         Check ("REQUESTs until Max_Requests",
                C.Current_State = Net.DHCP_Clients.Requesting);
         C.Tick (C.Next_Deadline);
         Check ("then a DISCOVER",
                C.Current_State = Net.DHCP_Clients.Selecting
                and then Last_Sent.Kind = 1);

         Answer (Now, 2, Last_Sent.Xid, Our_IP);
         Answer (Now, 6, Last_Sent.Xid, Any_Address);
         Check ("a NAK starts again",
                C.Current_State = Net.DHCP_Clients.Selecting
                and then C.Counts.Naks = 1 and then not L.Has_Address);
      end;

      --  After a restore: ask to keep the address.

      Answer (10, 2, Last_Sent.Xid, Our_IP);
      Answer (11, 5, Last_Sent.Xid, Our_IP);
      C.Restored (100);
      M := Last_Sent;
      Check ("after a restore, REQUEST the address the link has",
             C.Current_State = Net.DHCP_Clients.Rebooting
             and then L.Address = Our_IP
             and then M.Kind = 3 and then M.Requested = Our_IP
             and then M.Server = Any_Address and then M.Ciaddr = Any_Address
             and then M.To = Broadcast_Address);
      Answer (105, 5, M.Xid, Our_IP);
      Check ("an ACK keeps it",
             C.Current_State = Net.DHCP_Clients.Bound
             and then L.Address = Our_IP
             and then C.Next_Deadline = 105 + Lease / 2);
      C.Restored (200);
      Answer (205, 6, Last_Sent.Xid, Any_Address);
      Check ("a NAK clears it",
             C.Current_State = Net.DHCP_Clients.Selecting
             and then not L.Has_Address);

      --  An address set by hand stops the client.

      L.Set_Address (Our_IP, 24, Gateway_IP);
      C.Stop;
      Check ("stopped, with the address set by hand",
             not C.Is_Running and then L.Has_Address
             and then C.Next_Deadline = Time'Last);
      Device.Sent := 0;
      C.Tick (Time'Last - 1);
      C.Restored (300);
      Check ("and silent", Device.Sent = 0);
   end Test_DHCP_Client;

   -----------------
   -- Test_Echoes --
   -----------------

   procedure Test_Echoes is
      use Net.Echoes;
      T          : Table;
      S1, S2, S3 : Unsigned_16;
      Started    : Boolean;
      Host       : Natural;
      Result     : Outcome;
      Trip       : Time;
   begin
      Start (T, 1, 0, 1_000, S1, Started);
      Start (T, 1, 10, 1_000, S2, Started);
      Start (T, 2, 20, 500, S3, Started);
      Check ("start three echoes",
             Started and then S1 /= S2 and then S2 /= S3
             and then Count (T, 1) = 2 and then Count (T, 2) = 1);
      Check ("the first deadline", Next_Deadline (T) = 520);

      Reply (T, S2, 30, Host);
      Check ("a reply names its host", Host = 1);
      Check ("a later reply waits for the oldest",
             not Oldest_Has_Ended (T, 1));
      Take_Oldest (T, 1, Result, Trip);
      Check ("so Take_Oldest gives nothing yet",
             Result = Waiting and then Count (T, 1) = 2);

      Tick (T, 999);
      Check ("nothing times out early", not Oldest_Has_Ended (T, 1));
      Tick (T, 1_000);
      Check ("the oldest times out", Oldest_Has_Ended (T, 1));
      Take_Oldest (T, 1, Result, Trip);
      Check ("and is taken first", Result = Timed_Out);
      Take_Oldest (T, 1, Result, Trip);
      Check ("then the reply, with its round trip",
             Result = Replied and then Trip = 20 and then Count (T, 1) = 0);

      Check ("host 2's echo timed out at the same tick",
             Oldest_Has_Ended (T, 2));
      Reply (T, S3, 1_001, Host);
      Check ("a reply after the timeout matches nothing", Host = 0);
      Take_Oldest (T, 2, Result, Trip);
      Check ("so it stays timed out", Result = Timed_Out);

      Start (T, 3, 0, 100, S1, Started);
      Fail (T, S1, Host);
      Take_Oldest (T, 3, Result, Trip);
      Check ("an echo that fails", Host = 3 and then Result = Failed);

      Start (T, 3, 0, 100, S1, Started);
      Cancel (T, S1);
      Check ("a cancelled echo is forgotten", Count (T, 3) = 0);

      Start (T, 4, 0, 100, S1, Started);
      Fail_All (T);
      Take_Oldest (T, 4, Result, Trip);
      Check ("Fail_All fails what is waiting", Result = Failed);

      for I in 1 .. Max_Echoes loop
         Start (T, 5, 0, 100, S1, Started);
      end loop;
      Check ("the table holds Max_Echoes", Started);
      Start (T, 6, 0, 100, S2, Started);
      Check ("and refuses one more", not Started);
      declare
         Empty : Table;
      begin
         Check ("an empty table has no deadline",
                Next_Deadline (Empty) = Time'Last);
      end;
   end Test_Echoes;

   -------------------
   -- Test_Ethernet --
   -------------------

   procedure Test_Ethernet is
      Frame  : Octets (1 .. 14) := (others => 0);
      Header : Net.Ethernet.Header;
      Valid  : Boolean;
   begin
      Net.Ethernet.Put
        (Frame, (Broadcast_MAC, Gateway_MAC, Net.Ethernet.Type_ARP));
      Check ("write a header",
             Frame = (16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FF#,
                      16#52#, 16#55#, 16#0A#, 16#00#, 16#02#, 16#02#,
                      16#08#, 16#06#));
      Net.Ethernet.Parse (Frame, Header, Valid);
      Check ("read it",
             Valid
             and then Header.Destination = Broadcast_MAC
             and then Header.Source = Gateway_MAC
             and then Header.Ether_Type = Net.Ethernet.Type_ARP);
      Net.Ethernet.Parse (Frame (1 .. 13), Header, Valid);
      Check ("refuse a short frame", not Valid);
   end Test_Ethernet;

   ---------------
   -- Test_ICMP --
   ---------------

   procedure Test_ICMP is
      Message : Octets (1 .. Net.ICMP.Header_Size + 4) := (others => 0);
      Item    : Net.ICMP.Message;
      Valid   : Boolean;
   begin
      Net.ICMP.Put_Echo
        (Message, Net.ICMP.Echo_Request, 16#1234#, 7, (1, 2, 3, 4));
      Check ("an echo request's checksum covers it all",
             Net.Checksums.Checksum (Message) = 0);
      Net.ICMP.Parse (Message, Item, Valid);
      Check ("read it back",
             Valid
             and then Item.Kind = Net.ICMP.Echo_Request
             and then Item.Code = 0
             and then Item.Identifier = 16#1234#
             and then Item.Sequence = 7
             and then Message (9 .. 12) = (1, 2, 3, 4));
      Message (12) := 5;
      Net.ICMP.Parse (Message, Item, Valid);
      Check ("refuse a bad checksum", not Valid);
      Net.ICMP.Parse (Message (1 .. 7), Item, Valid);
      Check ("refuse a short message", not Valid);
   end Test_ICMP;

   ---------------
   -- Test_IPv4 --
   ---------------

   procedure Test_IPv4 is
      use Net.IPv4;
      Packet : Octets (1 .. 115) := (others => 0);
      Item   : Header;
      Result : Parse_Result;
   begin
      Packet (1 .. 20) :=
        (16#45#, 16#00#, 16#00#, 16#73#, 16#00#, 16#00#, 16#40#, 16#00#,
         16#40#, 16#11#, 16#B8#, 16#61#, 16#C0#, 16#A8#, 16#00#, 16#01#,
         16#C0#, 16#A8#, 16#00#, 16#C7#);
      Parse (Packet, Item, Result);
      Check ("parse a header",
             Result = Valid
             and then Item.Header_Length = 20
             and then Item.Total_Length = 115
             and then Item.Dont_Fragment
             and then not Is_Fragment (Item)
             and then Item.Time_To_Live = 64
             and then Item.Protocol = Protocol_UDP
             and then Item.Source = 16#C0_A8_00_01#
             and then Item.Destination = 16#C0_A8_00_C7#);

      Parse (Packet (1 .. 19), Item, Result);
      Check ("refuse a short header", Result = Too_Short);
      Parse (Packet (1 .. 114), Item, Result);
      Check ("refuse a packet longer than its data",
             Result = Bad_Total_Length);

      declare
         Padded : constant Octets := Packet & Octets'(1 .. 10 => 0);
      begin
         Parse (Padded, Item, Result);
         Check ("take a padded packet",
                Result = Valid and then Item.Total_Length = 115);
      end;

      declare
         Changed : Octets := Packet;
      begin
         Changed (16) := 2;
         Parse (Changed, Item, Result);
         Check ("refuse a bad checksum", Result = Bad_Checksum);
         Changed := Packet;
         Changed (1) := 16#65#;
         Parse (Changed, Item, Result);
         Check ("refuse version 6", Result = Not_Version_4);
         Changed := Packet;
         Changed (1) := 16#44#;
         Parse (Changed, Item, Result);
         Check ("refuse a 16-byte header", Result = Bad_Header_Length);
      end;

      --  A header with one word of options, which is skipped.

      declare
         Options : Octets (1 .. 28) := (others => 0);
      begin
         Options (1) := 16#46#;
         Options (4) := 28;
         Options (9) := 64;
         Options (10) := Protocol_UDP;
         Net.Put_IPv4 (Options, 13, Our_IP);
         Net.Put_IPv4 (Options, 17, Gateway_IP);
         Net.Put_16 (Options, 11, Net.Checksums.Checksum (Options (1 .. 24)));
         Parse (Options, Item, Result);
         Check ("parse a header with options",
                Result = Valid and then Item.Header_Length = 24
                and then Item.Total_Length = 28
                and then not Item.Dont_Fragment);
      end;

      declare
         Written : Octets (1 .. 24) := (others => 0);
      begin
         Put (Written, Our_IP, Gateway_IP, Protocol_ICMP, 16#1234#, 4);
         Parse (Written, Item, Result);
         Check ("write a header that reads back",
                Result = Valid
                and then Item.Total_Length = 24
                and then Item.Identification = 16#1234#
                and then Item.Dont_Fragment
                and then not Is_Fragment (Item)
                and then Item.Time_To_Live = Default_Time_To_Live
                and then Item.Protocol = Protocol_ICMP
                and then Item.Source = Our_IP
                and then Item.Destination = Gateway_IP);
      end;
   end Test_IPv4;

   ---------------
   -- Test_Link --
   ---------------

   procedure Test_Link is
      Device : aliased Recorder;
      Upper  : aliased Catcher;
      L      : Net.Links.Link (Device'Access);
      Result : Net.Links.Send_Result;
      MAC    : MAC_Address;
      Found  : Boolean;
      Data   : constant Octets (1 .. 4) := (1, 2, 3, 4);

      procedure Check_Request (Name : String; Target : IPv4_Address);
      --  The last frame is a broadcast ARP request from us for Target.

      -------------------
      -- Check_Request --
      -------------------

      procedure Check_Request (Name : String; Target : IPv4_Address) is
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.Ethernet.Header;
         Packet : Net.ARP.Packet;
         Valid  : Boolean;
      begin
         Net.Ethernet.Parse (Frame, Header, Valid);
         Net.ARP.Parse (Frame (15 .. Frame'Last), Packet, Valid);
         Check (Name,
                Frame'Length = Net.Ethernet.Min_Frame_Size
                and then Header.Destination = Broadcast_MAC
                and then Header.Source = Our_MAC
                and then Header.Ether_Type = Net.Ethernet.Type_ARP
                and then Valid
                and then Packet.Operation = Net.ARP.Request
                and then Packet.Sender_MAC = Our_MAC
                and then Packet.Sender_IP = L.Address
                and then Packet.Target_IP = Target);
      end Check_Request;

   begin
      L.Start (Our_MAC);
      L.Set_Receiver (Net.IPv4.Protocol_UDP, Upper'Unchecked_Access);

      Check ("no address at first", not L.Has_Address);
      L.Send (0, Gateway_IP, Net.IPv4.Protocol_UDP, Data, Result);
      Check ("send nothing without an address",
             Result = Net.Links.No_Address and then Device.Sent = 0);

      L.Set_Address (Our_IP, 24, Gateway_IP);
      Check ("the address",
             L.Has_Address and then L.Address = Our_IP
             and then L.Prefix = 24 and then L.Gateway = Gateway_IP);

      --  Sending to the gateway asks for its address, and holds the
      --  packet until the answer comes.

      L.Send (0, Gateway_IP, Net.IPv4.Protocol_UDP, Data, Result);
      Check ("hold a packet for an unknown neighbour",
             Result = Net.Links.Held and then Device.Sent = 1);
      Check_Request ("and ask for it", Gateway_IP);
      Check ("the next deadline is the next request",
             L.Next_Deadline = Net.Links.Request_Period);

      L.Send (1, Gateway_IP, Net.IPv4.Protocol_UDP, Data, Result);
      Check ("one packet held for each neighbour",
             Result = Net.Links.Busy and then Device.Sent = 1);

      L.Receive_Frame
        (10, ARP_Frame (Net.ARP.Reply, Our_MAC,
                        Gateway_MAC, Gateway_IP, Our_MAC, Our_IP));
      declare
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.Ethernet.Header;
         Packet : Net.IPv4.Header;
         Valid  : Boolean;
         Parsed : Net.IPv4.Parse_Result;
      begin
         Net.Ethernet.Parse (Frame, Header, Valid);
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Packet, Parsed);
         Check ("send the held packet when the answer comes",
                Device.Sent = 2
                and then Header.Destination = Gateway_MAC
                and then Header.Ether_Type = Net.Ethernet.Type_IPv4
                and then Parsed = Net.IPv4.Valid
                and then Packet.Source = Our_IP
                and then Packet.Destination = Gateway_IP
                and then Packet.Protocol = Net.IPv4.Protocol_UDP
                and then Packet.Total_Length = 24
                and then Frame (35 .. 38) = Data
                and then Frame'Length = Net.Ethernet.Min_Frame_Size);
      end;
      L.Lookup (Gateway_IP, MAC, Found);
      Check ("know the gateway", Found and then MAC = Gateway_MAC);

      L.Send (20, Remote_IP, Net.IPv4.Protocol_UDP, Data, Result);
      declare
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.Ethernet.Header;
         Packet : Net.IPv4.Header;
         Valid  : Boolean;
         Parsed : Net.IPv4.Parse_Result;
      begin
         Net.Ethernet.Parse (Frame, Header, Valid);
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Packet, Parsed);
         Check ("send to another network through the gateway",
                Result = Net.Links.Sent
                and then Device.Sent = 3
                and then Header.Destination = Gateway_MAC
                and then Packet.Destination = Remote_IP);
      end;

      --  Requests for our address are answered, and their sender is
      --  learnt; others are only learnt from if their sender is known.

      L.Receive_Frame
        (30, ARP_Frame (Net.ARP.Request, Broadcast_MAC,
                        Other_MAC, Other_IP, 0, Our_IP));
      declare
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.Ethernet.Header;
         Packet : Net.ARP.Packet;
         Valid  : Boolean;
      begin
         Net.Ethernet.Parse (Frame, Header, Valid);
         Net.ARP.Parse (Frame (15 .. Frame'Last), Packet, Valid);
         Check ("answer a request for our address",
                Device.Sent = 4
                and then Header.Destination = Other_MAC
                and then Valid
                and then Packet.Operation = Net.ARP.Reply
                and then Packet.Sender_MAC = Our_MAC
                and then Packet.Sender_IP = Our_IP
                and then Packet.Target_MAC = Other_MAC
                and then Packet.Target_IP = Other_IP);
      end;
      L.Lookup (Other_IP, MAC, Found);
      Check ("learn the asker", Found and then MAC = Other_MAC);

      L.Receive_Frame
        (40, ARP_Frame (Net.ARP.Request, Broadcast_MAC,
                        16#52_54_00_00_00_04#, 16#0A_00_02_04#,
                        0, 16#0A_00_02_05#));
      L.Lookup (16#0A_00_02_04#, MAC, Found);
      Check ("ignore a request for another address",
             Device.Sent = 4 and then not Found);

      --  IPv4 packets.

      L.Receive_Frame
        (50, IPv4_Frame (Our_MAC, Gateway_IP, Our_IP,
                         Net.IPv4.Protocol_UDP, (9, 8, 7)));
      Check ("deliver a packet for us",
             Upper.Received = 1
             and then Upper.Source = Gateway_IP
             and then Upper.Destination = Our_IP
             and then Upper.Size = 3
             and then Upper.Payload (1 .. 3) = (9, 8, 7));

      L.Receive_Frame
        (51, IPv4_Frame (Broadcast_MAC, Gateway_IP, 16#0A_00_02_FF#,
                         Net.IPv4.Protocol_UDP, (1 => 1)));
      L.Receive_Frame
        (52, IPv4_Frame (Broadcast_MAC, Gateway_IP, Broadcast_Address,
                         Net.IPv4.Protocol_UDP, (1 => 2)));
      Check ("deliver broadcasts",
             Upper.Received = 3
             and then Upper.Destination = Broadcast_Address);

      L.Receive_Frame
        (53, IPv4_Frame (Our_MAC, Gateway_IP, Other_IP,
                         Net.IPv4.Protocol_UDP, (1 => 3)));
      Check ("drop a packet for another host",
             Upper.Received = 3 and then L.Counts.Not_For_Us = 1);

      L.Receive_Frame
        (54, IPv4_Frame (Our_MAC, Gateway_IP, Our_IP,
                         Net.IPv4.Protocol_TCP, (1 => 4)));
      Check ("drop a packet with no receiver",
             L.Counts.No_Receiver = 1);

      declare
         Frame : Octets :=
           IPv4_Frame (Our_MAC, Gateway_IP, Our_IP,
                       Net.IPv4.Protocol_UDP, (1 => 5));
      begin
         Frame (30) := Frame (30) + 1;
         L.Receive_Frame (55, Frame);
         Check ("drop a packet with a bad checksum",
                Upper.Received = 3 and then L.Counts.Malformed = 1);

         Frame (30) := Frame (30) - 1;
         Frame (21) := 16#20#;
         Net.Put_16 (Frame, 25, 0);
         Net.Put_16
           (Frame, 25, Net.Checksums.Checksum (Frame (15 .. 34)));
         L.Receive_Frame (56, Frame);
         Check ("drop a fragment",
                Upper.Received = 3 and then L.Counts.Fragments = 1);
      end;

      L.Receive_Frame
        (57, IPv4_Frame (Other_MAC, Gateway_IP, Our_IP,
                         Net.IPv4.Protocol_UDP, (1 => 6)));
      Check ("drop a frame for another card",
             Upper.Received = 3 and then L.Counts.Not_For_Us = 2);

      declare
         Frame : Octets :=
           IPv4_Frame (Our_MAC, Gateway_IP, Our_IP,
                       Net.IPv4.Protocol_UDP, (1 => 7));
      begin
         Frame (13 .. 14) := (16#86#, 16#DD#);
         L.Receive_Frame (58, Frame);
         Check ("count an unknown type", L.Counts.Unknown_Type = 1);
      end;

      L.Receive_Frame (59, (1 .. 10 => 0));
      Check ("drop a short frame", L.Counts.Malformed = 2);

      --  A neighbour that never answers is asked three times, a second
      --  apart, and then its packet is given back as unreachable.

      L.Send (100, 16#0A_00_02_63#, Net.IPv4.Protocol_UDP, Data, Result);
      Check ("hold a packet for 10.0.2.99",
             Result = Net.Links.Held and then Device.Sent = 5);
      Check_Request ("ask for 10.0.2.99", 16#0A_00_02_63#);
      L.Tick (1_099);
      Check ("nothing before the deadline", Device.Sent = 5);
      L.Tick (1_100);
      Check ("ask a second time", Device.Sent = 6);
      L.Tick (2_100);
      Check ("ask a third time", Device.Sent = 7);
      L.Tick (3_100);
      Check ("then give up",
             Device.Sent = 7
             and then Upper.Unreachable_Count = 1
             and then Upper.Unreachable_To = 16#0A_00_02_63#
             and then Upper.Unreachable_Size = 4
             and then L.Counts.Unanswered = 1);
      L.Lookup (16#0A_00_02_63#, MAC, Found);
      Check ("and forget it", not Found);

      --  Answers are forgotten after Reachable_Time.

      L.Tick (10 + Net.Links.Reachable_Time - 1);
      L.Lookup (Gateway_IP, MAC, Found);
      Check ("remember the gateway until its time", Found);
      L.Tick (10 + Net.Links.Reachable_Time);
      L.Lookup (Gateway_IP, MAC, Found);
      Check ("then forget it", not Found);

      --  Probe asks once.

      L.Probe (700_000, Gateway_IP);
      Check_Request ("probe asks for the gateway", Gateway_IP);
      L.Probe (700_001, Gateway_IP);
      Check ("and doesn't ask again while it waits", Device.Sent = 8);

      --  Static entries outlast Forget_Neighbours.

      L.Add_Static (16#0A_00_02_32#, Other_MAC);
      L.Forget_Neighbours;
      L.Lookup (16#0A_00_02_32#, MAC, Found);
      Check ("keep a static entry", Found and then MAC = Other_MAC);
      L.Lookup (Other_IP, MAC, Found);
      Check ("forget the others", not Found);

      L.Send (700_002, Other_IP, Net.IPv4.Protocol_UDP,
              (1 .. Net.Links.Max_Payload_Size + 1 => 0), Result);
      Check ("refuse a payload too long for a frame",
             Result = Net.Links.Too_Long and then Device.Sent = 8);

      --  Every entry asking: no room for another.

      for Host in IPv4_Address range 100 .. 130 loop
         L.Send (700_003, 16#0A_00_02_00# + Host, Net.IPv4.Protocol_UDP,
                 Data, Result);
      end loop;
      Check ("a full table holds the last packet",
             Result = Net.Links.Held);
      L.Send (700_004, 16#0A_00_02_C8#, Net.IPv4.Protocol_UDP, Data,
              Result);
      Check ("and then has no room", Result = Net.Links.Busy);

      --  Without a gateway, other networks are out of reach.

      L.Set_Address (Our_IP, 24, Any_Address);
      L.Send (700_005, Remote_IP, Net.IPv4.Protocol_UDP, Data, Result);
      Check ("no route without a gateway", Result = Net.Links.No_Route);

      --  Without an address, broadcasts go from 0.0.0.0.

      L.Clear_Address;
      L.Send (700_006, Broadcast_Address, Net.IPv4.Protocol_UDP, Data,
              Result);
      declare
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.Ethernet.Header;
         Packet : Net.IPv4.Header;
         Valid  : Boolean;
         Parsed : Net.IPv4.Parse_Result;
      begin
         Net.Ethernet.Parse (Frame, Header, Valid);
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Packet, Parsed);
         Check ("broadcast without an address",
                Result = Net.Links.Sent
                and then Header.Destination = Broadcast_MAC
                and then Parsed = Net.IPv4.Valid
                and then Packet.Source = Any_Address
                and then Packet.Destination = Broadcast_Address);
      end;

      L.Receive_Frame
        (700_007, IPv4_Frame (Our_MAC, Gateway_IP, Our_IP,
                              Net.IPv4.Protocol_UDP, (1 => 8)));
      L.Receive_Frame
        (700_008, IPv4_Frame (Broadcast_MAC, Gateway_IP, Broadcast_Address,
                              Net.IPv4.Protocol_UDP, (1 => 9)));
      Check ("and take only broadcasts",
             Upper.Received = 4 and then Upper.Payload (1) = 9);
   end Test_Link;

   -------------------
   -- Test_Loopback --
   -------------------

   procedure Test_Loopback is
      Device  : aliased Recorder;
      L       : aliased Net.Links.Link (Device'Access);
      P       : Net.Pings.Pinger (L'Access);
      D       : Net.Datagrams.Endpoints (L'Access);
      Started : Boolean;
      Result  : Net.Echoes.Outcome;
      Trip    : Time;
      Sent    : Net.Links.Send_Result;
      A, B    : Net.Datagrams.Endpoint_Id;
      Took    : Net.Datagrams.Take_Result;
      Buffer  : Octets (1 .. 8);
      Last    : Index;

      Home : constant IPv4_Address := 16#7F_00_00_01#;  --  127.0.0.1

   begin
      L.Start (Our_MAC);
      P.Start (16#BEEF#);
      D.Start;

      Check ("127.0.0.0/8 is loopback",
             Net.Addresses.Is_Loopback (Home)
             and then Net.Addresses.Is_Loopback (16#7F_FF_FF_FF#)
             and then not Net.Addresses.Is_Loopback (16#80_00_00_01#)
             and then not Net.Addresses.Is_Loopback (Our_IP));
      Check ("127.0.0.1 is local without an address",
             L.Is_Local (Home) and then not L.Is_Local (Our_IP)
             and then L.Source_For (Home) = Home
             and then L.Source_For (Gateway_IP) = Any_Address);

      --  An echo to 127.0.0.1, with no address: the request and its
      --  reply go round the loop, and never reach the card.

      P.Echo (100, 1, Home, 1_000, Started);
      Check ("an echo to 127.0.0.1 waits in the loop queue",
             Started and then L.Has_Looped and then Device.Sent = 0
             and then not P.Has_Ended);
      L.Deliver_Looped (103);
      P.Take_Oldest (1, Result, Trip);
      Check ("delivering it answers it, request and reply",
             Result = Net.Echoes.Replied and then Trip = 3
             and then not L.Has_Looped and then Device.Sent = 0
             and then L.Counts.Looped = 2
             and then P.Counts.Requests_Answered = 1);

      --  The link's own address is local once it has one.

      L.Set_Address (Our_IP, 24, Gateway_IP);
      L.Add_Static (Gateway_IP, Gateway_MAC);
      Check ("the link's own address is local",
             L.Is_Local (Our_IP) and then L.Source_For (Home) = Home
             and then L.Source_For (Gateway_IP) = Our_IP);
      P.Echo (200, 1, Our_IP, 1_000, Started);
      L.Deliver_Looped (201);
      P.Take_Oldest (1, Result, Trip);
      Check ("an echo to the link's own address goes round the loop",
             Started and then Result = Net.Echoes.Replied
             and then Device.Sent = 0 and then L.Counts.Looped = 4);

      P.Echo (300, 1, 16#7F_01_02_03#, 1_000, Started);
      L.Deliver_Looped (300);
      P.Take_Oldest (1, Result, Trip);
      Check ("so does one to any address in 127.0.0.0/8",
             Started and then Result = Net.Echoes.Replied
             and then Device.Sent = 0);

      --  Martians: nothing from or to 127.0.0.0/8 comes from the wire.

      declare
         Request : Octets (1 .. Net.ICMP.Header_Size) := (others => 0);
      begin
         Net.ICMP.Put_Echo
           (Request, Net.ICMP.Echo_Request, 1, 1, (1 .. 0 => 0));
         L.Receive_Frame
           (400, IPv4_Frame (Our_MAC, Home, Our_IP,
                             Net.IPv4.Protocol_ICMP, Request));
         L.Receive_Frame
           (401, IPv4_Frame (Our_MAC, Gateway_IP, Home,
                             Net.IPv4.Protocol_ICMP, Request));
         Check ("packets from the wire from or to 127.0.0.0/8 are dropped",
                L.Counts.Martians = 2 and then Device.Sent = 0
                and then not L.Has_Looped);
      end;

      --  The queue is bounded.

      for I in 1 .. Net.Links.Loop_Size loop
         L.Send (500, Home, 99, (1, 2, 3), Sent);
      end loop;
      Check ("the loop queue holds Loop_Size packets",
             Sent = Net.Links.Sent);
      L.Send (500, Home, 99, (1, 2, 3), Sent);
      Check ("and then is busy", Sent = Net.Links.Busy);
      L.Deliver_Looped (501);
      Check ("delivering a protocol with no receiver",
             not L.Has_Looped
             and then L.Counts.No_Receiver = Net.Links.Loop_Size);

      L.Send (600, Home, 99, (1, 2, 3), Sent);
      L.Forget_Neighbours;
      Check ("a restore empties the loop queue", not L.Has_Looped);

      --  Two UDP endpoints on 127.0.0.1, each the other's remote end: A
      --  is given the first ephemeral port, and B the next.

      D.Open (Home, Net.Datagrams.First_Ephemeral + 1, 0, A);
      D.Open (Home, Net.Datagrams.First_Ephemeral, 0, B);
      Check ("two endpoints on 127.0.0.1",
             D.Local_Port (A) = Net.Datagrams.First_Ephemeral
             and then D.Local_Port (B) = Net.Datagrams.First_Ephemeral + 1);
      D.Send (700, A, (4, 5, 6), Sent);
      Check ("a datagram to 127.0.0.1 waits in the loop queue",
             Sent = Net.Links.Sent and then L.Has_Looped
             and then Device.Sent = 0);
      L.Deliver_Looped (701);
      D.Take (B, Buffer, Last, Took);
      Check ("and reaches the other endpoint",
             Took = Net.Datagrams.Taken and then Last = 3
             and then Buffer (1 .. 3) = (4, 5, 6)
             and then not D.Is_Ready (A));
      D.Send (702, B, (7, 8), Sent);
      L.Deliver_Looped (703);
      D.Take (A, Buffer, Last, Took);
      Check ("and back",
             Took = Net.Datagrams.Taken and then Last = 2
             and then Buffer (1 .. 2) = (7, 8));
   end Test_Loopback;

   ----------------
   -- Test_Pings --
   ----------------

   procedure Test_Pings is
      Device  : aliased Recorder;
      UDP     : aliased Catcher;
      L       : aliased Net.Links.Link (Device'Access);
      P       : Net.Pings.Pinger (L'Access);
      Started : Boolean;
      Result  : Net.Echoes.Outcome;
      Trip    : Time;
      Ours    : constant Unsigned_16 := 16#BEEF#;

      function ICMP_Frame
        (Destination : IPv4_Address;
         Message     : Octets)
         return Octets;
      --  A frame from the gateway to us with an ICMP message.

      procedure Last_Echo
        (Kind       : out Octet;
         Identifier : out Unsigned_16;
         Sequence   : out Unsigned_16;
         To         : out IPv4_Address);
      --  The ICMP message in the last frame that the link sent.

      function Unreachable_For
        (Protocol : Octet;
         Quoted   : Octets)
         return Octets;
      --  A destination unreachable that quotes a packet from us to the
      --  gateway, of Protocol, whose payload starts with Quoted.

      ----------------
      -- ICMP_Frame --
      ----------------

      function ICMP_Frame
        (Destination : IPv4_Address;
         Message     : Octets)
         return Octets
      is
      begin
         return IPv4_Frame
           (Our_MAC, Gateway_IP, Destination, Net.IPv4.Protocol_ICMP,
            Message);
      end ICMP_Frame;

      ---------------
      -- Last_Echo --
      ---------------

      procedure Last_Echo
        (Kind       : out Octet;
         Identifier : out Unsigned_16;
         Sequence   : out Unsigned_16;
         To         : out IPv4_Address)
      is
         Frame  : constant Octets := Last_Frame (Device);
         Header : Net.IPv4.Header;
         Parsed : Net.IPv4.Parse_Result;
         Item   : Net.ICMP.Message;
         Valid  : Boolean;
      begin
         Net.IPv4.Parse (Frame (15 .. Frame'Last), Header, Parsed);
         Net.ICMP.Parse
           (Frame (35 .. 14 + Index (Header.Total_Length)), Item, Valid);
         Kind := Item.Kind;
         Identifier := Item.Identifier;
         Sequence := Item.Sequence;
         To := Header.Destination;
      end Last_Echo;

      ---------------------
      -- Unreachable_For --
      ---------------------

      function Unreachable_For
        (Protocol : Octet;
         Quoted   : Octets)
         return Octets
      is
         Message : Octets (1 .. 8 + 20 + 8) := (others => 0);
      begin
         Message (1) := Net.ICMP.Destination_Unreachable;
         Message (2) := 1;
         Net.IPv4.Put
           (Message (9 .. 28), Our_IP, Gateway_IP, Protocol, 1, 8);
         Message (29 .. 36) := Quoted;
         Net.Put_16 (Message, 3, Net.Checksums.Checksum (Message));
         return Message;
      end Unreachable_For;

      Kind       : Octet;
      Identifier : Unsigned_16;
      Sequence   : Unsigned_16;
      To         : IPv4_Address;

   begin
      L.Start (Our_MAC);
      P.Start (Ours);
      P.Echo (0, 1, Gateway_IP, 1_000, Started);
      Check ("no echo without an address",
             not Started and then P.Next_Deadline = Time'Last);

      L.Set_Address (Our_IP, 24, Gateway_IP);
      L.Add_Static (Gateway_IP, Gateway_MAC);
      L.Set_Receiver (Net.IPv4.Protocol_UDP, UDP'Unchecked_Access);

      --  Answering.

      declare
         Request : Octets (1 .. Net.ICMP.Header_Size + 3) := (others => 0);
      begin
         Net.ICMP.Put_Echo
           (Request, Net.ICMP.Echo_Request, 16#4321#, 9, (7, 8, 9));
         Device.Sent := 0;
         L.Receive_Frame (100, ICMP_Frame (Our_IP, Request));
         Last_Echo (Kind, Identifier, Sequence, To);
         Check ("answer an echo request",
                Device.Sent = 1
                and then Kind = Net.ICMP.Echo_Reply
                and then Identifier = 16#4321#
                and then Sequence = 9
                and then To = Gateway_IP
                and then P.Counts.Requests_Answered = 1);

         L.Receive_Frame
           (101, ICMP_Frame (16#0A_00_02_FF#, Request));
         Check ("but not one sent to a broadcast address",
                Device.Sent = 1);
      end;

      --  An echo and its reply.

      P.Clear_Ended;
      Device.Sent := 0;
      P.Echo (200, 1, Gateway_IP, 1_000, Started);
      Last_Echo (Kind, Identifier, Sequence, To);
      Check ("send an echo request",
             Started and then Device.Sent = 1
             and then Kind = Net.ICMP.Echo_Request
             and then Identifier = Ours and then To = Gateway_IP);
      Check ("its deadline", P.Next_Deadline = 1_200);

      declare
         Reply : Octets (1 .. Net.ICMP.Header_Size) := (others => 0);
      begin
         Net.ICMP.Put_Echo
           (Reply, Net.ICMP.Echo_Reply, 16#1111#, Sequence, (1 .. 0 => 0));
         L.Receive_Frame (205, ICMP_Frame (Our_IP, Reply));
         Check ("a reply with another identifier matches nothing",
                not P.Has_Ended and then P.Counts.Unmatched = 1);

         Net.ICMP.Put_Echo
           (Reply, Net.ICMP.Echo_Reply, Ours, Sequence, (1 .. 0 => 0));
         L.Receive_Frame (207, ICMP_Frame (Our_IP, Reply));
      end;
      P.Take_Oldest (1, Result, Trip);
      Check ("the reply ends the echo, with its round trip",
             P.Counts.Replies = 1
             and then Result = Net.Echoes.Replied and then Trip = 7);

      --  A destination unreachable fails the echo that it quotes.

      P.Clear_Ended;
      P.Echo (300, 2, Gateway_IP, 1_000, Started);
      declare
         Request : constant Octets := Last_Frame (Device);
      begin
         L.Receive_Frame
           (301, ICMP_Frame
                   (Our_IP,
                    Unreachable_For
                      (Net.IPv4.Protocol_ICMP, Request (35 .. 42))));
      end;
      P.Take_Oldest (2, Result, Trip);
      Check ("an unreachable fails its echo",
             P.Has_Ended and then Result = Net.Echoes.Failed);

      L.Receive_Frame
        (302, ICMP_Frame
                (Our_IP,
                 Unreachable_For
                   (Net.IPv4.Protocol_UDP, (1, 2, 3, 4, 5, 6, 7, 8))));
      Check ("and goes to another protocol's receiver",
             UDP.Unreachable_Count = 1
             and then UDP.Unreachable_To = Gateway_IP
             and then UDP.Unreachable_Size = 8);

      --  A neighbour that never answers ARP fails its echo.

      P.Echo (400, 3, 16#0A_00_02_63#, 10_000, Started);
      Check ("an echo for an unknown neighbour waits for ARP", Started);
      L.Tick (1_400);
      L.Tick (2_400);
      L.Tick (3_400);
      P.Take_Oldest (3, Result, Trip);
      Check ("and fails when ARP gives up", Result = Net.Echoes.Failed);

      --  Timeouts.

      P.Echo (500, 4, Gateway_IP, 100, Started);
      P.Tick (599);
      Check ("no timeout early", not P.Oldest_Has_Ended (4));
      P.Clear_Ended;
      P.Tick (600);
      P.Take_Oldest (4, Result, Trip);
      Check ("a timeout",
             P.Has_Ended and then Result = Net.Echoes.Timed_Out);

      P.Echo (700, 5, Gateway_IP, 100, Started);
      P.Fail_All;
      P.Take_Oldest (5, Result, Trip);
      Check ("a restore fails every echo", Result = Net.Echoes.Failed);

      --  No route.

      L.Set_Address (Our_IP, 24, Any_Address);
      P.Echo (800, 6, Remote_IP, 100, Started);
      Check ("no echo without a route",
             not Started and then P.Next_Deadline = Time'Last);
   end Test_Pings;

   --------------
   -- Test_TCP --
   --------------

   procedure Test_TCP is
      use Net.TCP;

      procedure Seal (Data : in out Octets);
      --  Write Data's checksum again, after a test has changed it, for a
      --  segment from Our_IP to Other_IP.

      function Sealed (Data : Octets) return Boolean;
      --  Whether Data's checksum is the one worked out here, from the
      --  pseudo-header's bytes, rather than by Net.Checksums.Pseudo_Header.

      ----------
      -- Seal --
      ----------

      procedure Seal (Data : in out Octets) is
      begin
         Put_16 (Data, Data'First + 16, 0);
         Put_16 (Data, Data'First + 16,
                 Net.Checksums.Finish
                   (Net.Checksums.Add
                      (Net.Checksums.Pseudo_Header
                         (Our_IP, Other_IP, Net.IPv4.Protocol_TCP,
                          Data'Length),
                       Data)));
      end Seal;

      ------------
      -- Sealed --
      ------------

      function Sealed (Data : Octets) return Boolean is
         Whole : Octets (1 .. 12 + Data'Length) := (others => 0);
      begin
         Put_IPv4 (Whole, 1, Our_IP);
         Put_IPv4 (Whole, 5, Other_IP);
         Whole (10) := 6;
         Put_16 (Whole, 11, Unsigned_16 (Data'Length));
         Whole (13 .. Whole'Last) := Data;
         Whole (13 + 16 .. 13 + 17) := (0, 0);
         return Net.Checksums.Checksum (Whole) = Get_16 (Data, 17);
      end Sealed;

      Item   : Header;
      Result : Parse_Result;

   begin
      declare
         SYN  : constant Header :=
           (Source_Port      => 16#C000#,
            Destination_Port => 80,
            Sequence         => 16#1234_5678#,
            Acknowledgement  => 0,
            Control          => (SYN => True, others => False),
            Window           => 8192,
            Urgent           => 0,
            MSS              => 1460,
            Header_Length    => 0);
         Data : Octets (1 .. 24) := (others => 16#EE#);
      begin
         Check ("a SYN with a size option has a 24-byte header",
                Header_Size (SYN) = 24);
         Put (Data, Our_IP, Other_IP, SYN, (1 .. 0 => 0));
         Check ("a SYN's header",
                Get_16 (Data, 1) = 16#C000# and then Get_16 (Data, 3) = 80
                and then Get_32 (Data, 5) = 16#1234_5678#
                and then Get_32 (Data, 9) = 0
                and then Data (13) = 16#60# and then Data (14) = 16#02#
                and then Get_16 (Data, 15) = 8192
                and then Get_16 (Data, 19) = 0);
         Check ("its size option",
                Data (21 .. 22) = (2, 4) and then Get_16 (Data, 23) = 1460);
         Check ("its checksum over the pseudo-header", Sealed (Data));

         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("parse it",
                Result = Valid and then Item.Source_Port = 16#C000#
                and then Item.Destination_Port = 80
                and then Item.Sequence = 16#1234_5678#
                and then Item.Control = (SYN => True, others => False)
                and then Item.Window = 8192 and then Item.MSS = 1460
                and then Item.Header_Length = 24);
         Check ("a SYN uses one sequence number",
                Segment_Length (Item, 0) = 1);

         Parse (Data, Our_IP, Gateway_IP, Item, Result);
         Check ("the pseudo-header's addresses are checked",
                Result = Bad_Checksum);

         Data (24) := Data (24) + 1;
         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("so are the options", Result = Bad_Checksum);
      end;

      declare
         Data_Header : constant Header :=
           (Source_Port      => 80,
            Destination_Port => 16#C000#,
            Sequence         => 16#FFFF_FFFE#,
            Acknowledgement  => 16#1234_5679#,
            Control          => (ACK | PSH | FIN => True, others => False),
            Window           => 65_535,
            Urgent           => 0,
            MSS              => 0,
            Header_Length    => 0);
         Data : Octets (1 .. 23) := (others => 0);
      begin
         Put (Data, Our_IP, Other_IP, Data_Header, (16#61#, 16#62#, 16#63#));
         Check ("a segment with data has a 20-byte header",
                Data (13) = 16#50# and then Data (14) = 16#19#
                and then Data (21 .. 23) = (16#61#, 16#62#, 16#63#));
         Check ("and its checksum", Sealed (Data));
         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("parse it",
                Result = Valid and then Item.Header_Length = 20
                and then Item.Acknowledgement = 16#1234_5679#
                and then Item.Control
                  = (ACK | PSH | FIN => True, others => False)
                and then Item.MSS = 0);
         Check ("its data and FIN use four sequence numbers",
                Segment_Length (Item, 3) = 4);

         Data (16 .. 17) := (0, 0);
         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("a checksum of 0 is checked, not none",
                Result = Bad_Checksum);

         Check ("the ports and sequence number of a quoted segment",
                Ports_Of (Data (1 .. 8)).Source_Port = 80
                and then Ports_Of (Data (1 .. 8)).Destination_Port = 16#C000#
                and then Ports_Of (Data (1 .. 8)).Sequence = 16#FFFF_FFFE#);
      end;

      declare
         Data : Octets (1 .. 20) := (others => 0);
      begin
         Put (Data, Our_IP, Other_IP,
              (Control => (RST => True, others => False), others => <>),
              (1 .. 0 => 0));
         Check ("a reset", Data (14) = 16#04#);
         Parse (Data (1 .. 19), Our_IP, Other_IP, Item, Result);
         Check ("too short", Result = Too_Short);
         Data (13) := 16#40#;
         Seal (Data);
         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("a data offset under 20 bytes", Result = Bad_Offset);
         Data (13) := 16#60#;
         Seal (Data);
         Parse (Data, Our_IP, Other_IP, Item, Result);
         Check ("a data offset past the data", Result = Bad_Offset);
      end;

      declare
         --  A header with 12 bytes of options, before a byte of data.

         Data : Octets (1 .. 33) := (others => 0);

         procedure Try
           (Name    : String;
            Options : Octets;
            Ok      : Boolean;
            MSS     : Natural := 0)
           with Pre => Options'Length = 12;

         ---------
         -- Try --
         ---------

         procedure Try
           (Name    : String;
            Options : Octets;
            Ok      : Boolean;
            MSS     : Natural := 0)
         is
         begin
            Data (13) := 16#80#;
            Data (21 .. 32) := Options;
            Data (33) := 16#7A#;
            Seal (Data);
            Parse (Data, Our_IP, Other_IP, Item, Result);
            Check (Name,
                   (if Ok
                    then Result = Valid and then Item.MSS = MSS
                         and then Item.Header_Length = 32
                    else Result = Bad_Option));
         end Try;

      begin
         Put (Data (1 .. 20), Our_IP, Other_IP, (others => <>),
              (1 .. 0 => 0));
         Try ("no-operations before the size option",
              (1, 1, 2, 4, 16#05#, 16#B4#, 0, 0, 0, 0, 0, 0), True, 1460);
         Try ("an unknown option is skipped",
              (8, 10, 1, 2, 3, 4, 5, 6, 7, 8, 2, 2), False);
         Try ("an option past the header",
              (1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 8, 3), False);
         Try ("an option with a length under 2",
              (1, 8, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0), False);
         Try ("a kind with no room for its length",
              (1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 8), False);
         Try ("a size option of the wrong length",
              (2, 3, 16#05#, 0, 0, 0, 0, 0, 0, 0, 0, 0), False);
         Try ("an unknown option, then the size",
              (8, 6, 1, 2, 3, 4, 2, 4, 16#02#, 16#18#, 0, 0), True, 536);
         Try ("nothing is read after the end of the options",
              (0, 8, 1, 2, 3, 4, 2, 3, 0, 0, 0, 0), True, 0);
      end;

      Check ("1 is before 2", Before (1, 2) and then not Before (2, 1));
      Check ("nothing is before itself",
             not Before (7, 7) and then At_Or_Before (7, 7));
      Check ("numbers wrap around",
             Before (16#FFFF_FFF0#, 5) and then not Before (5, 16#FFFF_FFF0#)
             and then At_Or_Before (16#FFFF_FFFF#, 0));
      Check ("of two numbers half the space apart, neither is first",
             not Before (0, 2 ** 31) and then not Before (2 ** 31, 0));
   end Test_TCP;

   --------------
   -- Test_UDP --
   --------------

   procedure Test_UDP is
      use Net.UDP;
      Data   : Octets (1 .. 11) := (others => 0);
      Item   : Header;
      Result : Parse_Result;
   begin
      Put (Data, Our_IP, Other_IP, 16#C000#, 53, (1, 2, 3));
      Check ("a datagram's header",
             Get_16 (Data, 1) = 16#C000# and then Get_16 (Data, 3) = 53
             and then Get_16 (Data, 5) = 11);
      Check ("its checksum over the pseudo-header",
             Get_16 (Data, 7) = 16#238F#);

      Parse (Data, Our_IP, Other_IP, Item, Result);
      Check ("parse it",
             Result = Valid and then Item.Source_Port = 16#C000#
             and then Item.Destination_Port = 53 and then Item.Length = 11);

      Parse (Data, Our_IP, Gateway_IP, Item, Result);
      Check ("the pseudo-header's addresses are checked",
             Result = Bad_Checksum);

      declare
         Padded : Octets (1 .. 20) := (others => 0);
      begin
         Padded (1 .. 11) := Data;
         Parse (Padded, Our_IP, Other_IP, Item, Result);
         Check ("padding after the datagram is ignored",
                Result = Valid and then Item.Length = 11);
      end;

      Data (7 .. 8) := (0, 0);
      Parse (Data, Our_IP, Gateway_IP, Item, Result);
      Check ("a checksum of 0 is none", Result = Valid);

      Parse (Data (1 .. 7), Our_IP, Other_IP, Item, Result);
      Check ("too short", Result = Too_Short);
      Put_16 (Data, 5, 12);
      Parse (Data, Our_IP, Other_IP, Item, Result);
      Check ("a length longer than the data", Result = Bad_Length);
      Put_16 (Data, 5, 7);
      Parse (Data, Our_IP, Other_IP, Item, Result);
      Check ("a length shorter than a header", Result = Bad_Length);

      Check ("the ports of a quoted datagram",
             Ports_Of ((16#C0#, 16#01#, 0, 53)).Source_Port = 16#C001#
             and then Ports_Of ((16#C0#, 16#01#, 0, 53)).Destination_Port
               = 53);
   end Test_UDP;

   -----------------
   -- Unreachable --
   -----------------

   overriding procedure Unreachable
     (Item        : in out Catcher;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      pragma Unreferenced (Now);
   begin
      Item.Unreachable_Count := Item.Unreachable_Count + 1;
      Item.Unreachable_To := Destination;
      Item.Unreachable_Size := Payload'Length;
   end Unreachable;

begin
   Test_Addresses;
   Test_Checksums;
   Test_Ethernet;
   Test_ARP;
   Test_IPv4;
   Test_Link;
   Test_Loopback;
   Test_ICMP;
   Test_Echoes;
   Test_Pings;
   Test_UDP;
   Test_Datagrams;
   Test_TCP;
   Test_DHCP;
   Test_DHCP_Client;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Net;
