with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;                 use Interfaces;

with Net;                        use Net;
with Net.Addresses;
with Net.ARP;
with Net.Checksums;
with Net.Echoes;
with Net.Ethernet;
with Net.ICMP;
with Net.IPv4;
with Net.Links;
with Net.Pings;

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
   procedure Test_Echoes;
   procedure Test_Ethernet;
   procedure Test_ICMP;
   procedure Test_IPv4;
   procedure Test_Link;
   procedure Test_Pings;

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
   Test_ICMP;
   Test_Echoes;
   Test_Pings;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Net;
