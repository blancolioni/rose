with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;

with NTP;                        use NTP;
with NTP.Packets;                use NTP.Packets;
with NTP.Polling;
with NTP.Selection;              use NTP.Selection;
with NTP.Server_Lists;

procedure Test_NTP is

   --  The tests of the NTP client's protocol code (#1881, #1883), run on the
   --  host. Each check is reported, and the exit status is 1 if any
   --  failed.

   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Interfaces.Unsigned_64;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   Era_Offset : constant := 2_208_988_800;
   --  The seconds from 1900 to 1970.

   Nonce : constant Timestamp := 16#0123_4567_89AB_CDEF#;

   function At_Second
     (Seconds : Interfaces.Unsigned_64;
      Nanos   : Interfaces.Unsigned_64 := 0)
      return Real_Time
   is (Real_Time (Seconds * 1_000_000_000 + Nanos));
   --  The local time Seconds and Nanos after 1970.

   procedure Check (Name : String; Ok : Boolean);

   function From_Hex (Text : String) return Octets;

   function Near
     (Value    : Nanoseconds;
      Expected : Nanoseconds;
      Within   : Nanoseconds := 1)
      return Boolean
   is (abs (Value - Expected) <= Within);

   function Reply_Packet
     (Leap     : Octet := 0;
      Version  : Octet := 4;
      Mode     : Octet := 4;
      Stratum  : Octet := 2;
      Code     : String := "GPS ";
      Origin   : Timestamp := Nonce;
      Received : Timestamp := 0;
      Sent     : Timestamp := 0)
      return Octets
     with Pre => Code'Length = 4;
   --  A reply with these fields, and the rest zero.

   procedure Test_Era;

   procedure Test_Kisses;

   procedure Test_Polling;

   procedure Test_Rejections;

   procedure Test_Request;

   procedure Test_Round_Trips;

   procedure Test_Selection;

   procedure Test_Server_Lists;

   procedure Test_Captured;

   function Server_Time
     (Seconds  : Interfaces.Unsigned_64;
      Fraction : Interfaces.Unsigned_64 := 0)
      return Timestamp
   is (Timestamp ((Seconds mod 2 ** 32) * 2 ** 32 + Fraction));
   --  An NTP timestamp, Seconds after 1900 in whichever era.

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if Ok then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL " & Name);
      end if;
   end Check;

   --------------
   -- From_Hex --
   --------------

   function From_Hex (Text : String) return Octets is
      Result : Octets (1 .. Index (Text'Length / 2));

      function Digit (C : Character) return Octet
      is (case C is
             when '0' .. '9' => Character'Pos (C) - Character'Pos ('0'),
             when 'a' .. 'f' => Character'Pos (C) - Character'Pos ('a') + 10,
             when others     => 0);

   begin
      for I in Result'Range loop
         declare
            At_Text : constant Positive :=
                        Text'First + 2 * (Natural (I) - 1);
         begin
            Result (I) :=
              Digit (Text (At_Text)) * 16 + Digit (Text (At_Text + 1));
         end;
      end loop;
      return Result;
   end From_Hex;

   ------------------
   -- Reply_Packet --
   ------------------

   function Reply_Packet
     (Leap     : Octet := 0;
      Version  : Octet := 4;
      Mode     : Octet := 4;
      Stratum  : Octet := 2;
      Code     : String := "GPS ";
      Origin   : Timestamp := Nonce;
      Received : Timestamp := 0;
      Sent     : Timestamp := 0)
      return Octets
   is
      Result : Octets (1 .. Packet_Size) := (others => 0);

      procedure Put_64 (First : Index; Value : Timestamp);

      procedure Put_64 (First : Index; Value : Timestamp) is
         Rest : Timestamp := Value;
      begin
         for I in reverse First .. First + 7 loop
            Result (I) := Octet (Rest mod 256);
            Rest := Rest / 256;
         end loop;
      end Put_64;

   begin
      Result (1) := Leap * 64 + Version * 8 + Mode;
      Result (2) := Stratum;
      for I in Code'Range loop
         Result (13 + Index (I - Code'First)) := Character'Pos (Code (I));
      end loop;
      Put_64 (25, Origin);
      Put_64 (33, Received);
      Put_64 (41, Sent);
      return Result;
   end Reply_Packet;

   -------------------
   -- Test_Captured --
   -------------------

   procedure Test_Captured is

      --  A reply from a pool.ntp.org server (stratum 2) to a request
      --  with Nonce, captured on 2026-12-26 with the local times it was
      --  sent and answered. Computed exactly, in rational numbers:
      --  offset 691,464.1 ns, round trip 7,155,867.5 ns.

      Data : constant Octets :=
               From_Hex
                 ("240200e30000000400000006c0a8100c"
                  & "eed9f8c698dc4d910123456789abcdef"
                  & "eed9f8c8ae65270beed9f8c8ae6a720c");
      Item : constant Reply :=
               Parse (Data, Nonce,
                      Sent     => 1_798_273_608_676_961_567,
                      Received => 1_798_273_608_684_198_199);
   begin
      Check ("captured: usable", Item.Kind = Usable);
      Check ("captured: stratum 2", Item.Stratum = 2);
      Check ("captured: offset", Near (Item.Offset, 691_464, 2));
      Check ("captured: round trip",
             Near (Item.Round_Trip, 7_155_867, 2));
   end Test_Captured;

   --------------
   -- Test_Era --
   --------------

   procedure Test_Era is
      use Interfaces;

      Era_End : constant Unsigned_64 := 2 ** 32 - Era_Offset;
      --  2036-02-07 06:28:16, in seconds since 1970: NTP's first era
      --  ends.
   begin
      --  Timestamps and differences.

      Check ("era: 1970 in NTP's format",
             To_Timestamp (0) = Server_Time (Era_Offset));
      Check ("era: half a second's fraction",
             To_Timestamp (At_Second (0, 500_000_000))
             = Server_Time (Era_Offset, 2 ** 31));
      Check ("era: 2036 wraps to second 0",
             To_Timestamp (At_Second (Era_End)) = Server_Time (0));
      Check ("era: a difference across the boundary",
             Difference (Server_Time (1), Server_Time (2 ** 32 - 1))
             = 2 * Second);
      Check ("era: the same difference, the other way",
             Difference (Server_Time (2 ** 32 - 1), Server_Time (1))
             = -2 * Second);
      Check ("era: a fraction rounds to the nanosecond",
             Difference (Server_Time (0, 1), Server_Time (0)) = 0
             and then Difference (Server_Time (0, 3), Server_Time (0)) = 1);
      Check ("era: local times survive the round trip",
             Difference (To_Timestamp (At_Second (1_798_273_608, 17)),
                         To_Timestamp (At_Second (946_684_800, 5)))
             = Nanoseconds (1_798_273_608 - 946_684_800) * Second + 12);

      --  A reply from just after the boundary, to a clock just before.

      declare
         Local : constant Real_Time :=
                   At_Second (Era_End - 1, 500_000_000);
         Item  : constant Reply :=
                   Parse (Reply_Packet
                            (Received => Server_Time (0, 2 ** 31),
                             Sent     => Server_Time (0, 2 ** 31)),
                          Nonce, Local, Local);
      begin
         Check ("era: a server past 2036 is a second ahead",
                Item.Kind = Usable and then Near (Item.Offset, Second));
      end;

      --  And the other way.

      declare
         Local : constant Real_Time := At_Second (Era_End + 1);
         Item  : constant Reply :=
                   Parse (Reply_Packet
                            (Received => Server_Time (2 ** 32 - 1),
                             Sent     => Server_Time (2 ** 32 - 1)),
                          Nonce, Local, Local);
      begin
         Check ("era: a server before 2036 is two seconds behind",
                Item.Kind = Usable and then Near (Item.Offset, -2 * Second));
      end;

      --  A dead RTC starts the clock in 2000; the server says late 2026.

      declare
         Local  : constant Real_Time := At_Second (946_684_800);
         Server : constant Unsigned_64 := 1_798_273_608;
         Item   : constant Reply :=
                    Parse (Reply_Packet
                             (Received => Server_Time (Server + Era_Offset),
                              Sent     => Server_Time (Server + Era_Offset)),
                           Nonce, Local, Local);
      begin
         Check ("era: a clock 27 years behind",
                Item.Kind = Usable
                and then Item.Offset
                  = Nanoseconds (Server - 946_684_800) * Second);
      end;
   end Test_Era;

   -----------------
   -- Test_Kisses --
   -----------------

   procedure Test_Kisses is

      function Kind_Of (Code : String) return Reply_Kind
      is (Parse (Reply_Packet (Leap => 3, Stratum => 0, Code => Code,
                               Sent => Server_Time (1)),
                 Nonce, 0, 0).Kind);

   begin
      Check ("kiss: RATE", Kind_Of ("RATE") = Kiss_Rate);
      Check ("kiss: DENY", Kind_Of ("DENY") = Kiss_Deny);
      Check ("kiss: RSTR", Kind_Of ("RSTR") = Kiss_Deny);
      Check ("kiss: another code", Kind_Of ("INIT") = Kiss_Other);
      Check ("kiss: one that doesn't carry the nonce is ignored",
             Parse (Reply_Packet (Stratum => 0, Code => "DENY",
                                  Origin  => Nonce + 1),
                    Nonce, 0, 0).Kind = Other_Request);
   end Test_Kisses;

   ------------------
   -- Test_Polling --
   ------------------

   procedure Test_Polling is
      use NTP.Polling;

      P       : Poller;
      Servers : Slot_Servers;
      Slots   : Slot_Count;
      Correct : Boolean;
      Offset  : Nanoseconds;

      function At_Time (Seconds : Natural) return Moment
      is (Moment (Seconds) * 1_000_000_000);

      procedure Answer (Slot : Slot_Index; Value : Nanoseconds);
      --  A usable reply to Slot, with Value as its offset.

      procedure Kiss (Slot : Slot_Index; Kind : NTP.Packets.Kiss_Kind);

      procedure Answer (Slot : Slot_Index; Value : Nanoseconds) is
      begin
         Take_Reply (P, Slot, (Kind => Usable, Stratum => 2,
                               Offset => Value, Round_Trip => 0));
      end Answer;

      procedure Kiss (Slot : Slot_Index; Kind : NTP.Packets.Kiss_Kind) is
      begin
         Take_Reply (P, Slot, (Kind => Kind, others => <>));
      end Kiss;

   begin
      Start (P, At_Time (5));
      Check ("polling: first round due at the start",
             not In_Round (P) and then Next_Event (P) = At_Time (5));

      Set_Servers (P, (To_Name ("a"), To_Name ("b"), To_Name ("a"),
                       To_Name (""), To_Name ("c"), To_Name ("d"),
                       To_Name ("e")));
      Check ("polling: duplicate and empty names left out",
             Count (P) = 5 and then Image (Server (P, 3)) = "c"
             and then Image (Server (P, 5)) = "e");

      --  An untrusted clock: the first four servers, and agreement.

      Start_Round (P, At_Time (5), False, Servers, Slots);
      Check ("polling: a round asks four",
             Slots = 4 and then In_Round (P)
             and then Servers (1 .. 4) = (1, 2, 3, 4)
             and then Next_Event (P) = At_Time (7));
      Answer (1, 1_000 * Millisecond);
      Answer (2, 1_020 * Millisecond);
      Answer (3, 1_010 * Millisecond);
      Check ("polling: a round waits for every slot", not All_Answered (P));
      Abandon (P, 4);
      Answer (4, 9 * Second);
      Check ("polling: an abandoned slot isn't waited for",
             All_Answered (P));
      Finish_Round (P, At_Time (6), False, Correct, Offset);
      Check ("polling: an untrusted clock is corrected by the median",
             Correct and then Offset = 1_010 * Millisecond
             and then not In_Round (P));
      Check ("polling: then rarely",
             Next_Event (P) = At_Time (6 + 1_024));

      --  A trusted clock within the threshold is left alone.

      Start_Round (P, At_Time (1_030), True, Servers, Slots);
      Answer (1, 400 * Millisecond);
      Answer (2, 450 * Millisecond);
      Finish_Round (P, At_Time (1_031), True, Correct, Offset);
      Check ("polling: a trusted clock less than 0.5 s off is left",
             not Correct and then Offset = 425 * Millisecond);

      --  While trusted, a server isn't asked twice within 64 s.

      Start_Round (P, At_Time (1_040), True, Servers, Slots);
      Check ("polling: only the server not asked within 64 s",
             Slots = 1 and then Servers (1) = 5);
      Answer (1, 2 * Second);
      Finish_Round (P, At_Time (1_041), True, Correct, Offset);
      Check ("polling: one answer is no agreement",
             not Correct and then Next_Event (P) = At_Time (1_043));
      Start_Round (P, At_Time (1_043), True, Servers, Slots);
      Check ("polling: a round with no server to ask",
             Slots = 0 and then not In_Round (P)
             and then Next_Event (P) = At_Time (1_047));
      Start_Round (P, At_Time (1_047), False, Servers, Slots);
      Check ("polling: an untrusted clock asks anyway", Slots = 4);
      Answer (1, -600 * Millisecond);
      Answer (2, -610 * Millisecond);
      Finish_Round (P, At_Time (1_048), True, Correct, Offset);
      Check ("polling: a trusted clock more than 0.5 s off is corrected",
             Correct and then Offset = -605 * Millisecond);

      --  Disagreement backs off from 2 s to 64 s.

      Restored (P, At_Time (2_000));
      Check ("polling: a restore asks at once",
             not In_Round (P) and then Next_Event (P) = At_Time (2_000));
      declare
         Now      : Natural := 2_000;
         Expected : constant array (1 .. 8) of Natural :=
                      (2, 4, 8, 16, 32, 64, 64, 64);
         Waits_Ok : Boolean := True;
      begin
         for Wait of Expected loop
            Start_Round (P, At_Time (Now), False, Servers, Slots);
            Answer (1, 0);
            Answer (2, 5 * Second);
            Finish_Round (P, At_Time (Now), False, Correct, Offset);
            Waits_Ok := Waits_Ok and then not Correct
              and then Next_Event (P) = At_Time (Now + Wait);
            Now := Now + Wait;
         end loop;
         Check ("polling: disagreement backs off to 64 s", Waits_Ok);
      end;

      --  Kiss-o'-Death.

      Restored (P, At_Time (3_000));
      Start_Round (P, At_Time (3_000), True, Servers, Slots);
      Kiss (1, Kiss_Deny);
      Kiss (2, Kiss_Rate);
      Check ("polling: a kissed slot isn't waited for",
             Slots = 4 and then not All_Answered (P));
      Answer (1, 0);
      Answer (3, 0);
      Answer (4, 0);
      Check ("polling: a kissed slot's answer is not taken",
             All_Answered (P));
      Finish_Round (P, At_Time (3_001), True, Correct, Offset);
      Start_Round (P, At_Time (3_100), True, Servers, Slots);
      Check ("polling: DENY drops a server, RATE doubles its interval",
             Slots = 3 and then Servers (1 .. 3) = (3, 4, 5));
      Finish_Round (P, At_Time (3_101), True, Correct, Offset);
      Start_Round (P, At_Time (3_130), True, Servers, Slots);
      Check ("polling: after 128 s it is asked again",
             Slots >= 1 and then Servers (1) = 2);
      Finish_Round (P, At_Time (3_131), True, Correct, Offset);

      Set_Servers (P, (To_Name ("a"), To_Name ("b"), To_Name ("c")));
      Start_Round (P, At_Time (5_000), False, Servers, Slots);
      Check ("polling: a dropped server stays dropped in a new list",
             Slots = 2
             and then (Servers (1 .. 2) = (2, 3)
                       or else Servers (1 .. 2) = (3, 2)));
      Finish_Round (P, At_Time (5_001), False, Correct, Offset);
      Set_Servers (P, (To_Name ("b"), To_Name ("c")));
      Set_Servers (P, (To_Name ("a"), To_Name ("b"), To_Name ("c")));
      Start_Round (P, At_Time (5_002), False, Servers, Slots);
      Check ("polling: one that left the list comes back afresh",
             Slots = 3);
      Finish_Round (P, At_Time (5_003), False, Correct, Offset);

      Restored (P, At_Time (6_000));
      Set_Servers (P, (To_Name ("a"), To_Name ("b"), To_Name ("c"),
                       To_Name ("d")));
      Start_Round (P, At_Time (6_000), False, Servers, Slots);
      Check ("polling: a restore asks a dropped server again", Slots = 4);

      --  An offset the clock refused.

      Answer (1, -90 * Second);
      Answer (2, -90 * Second);
      Finish_Round (P, At_Time (6_001), True, Correct, Offset);
      Check ("polling: a large step back is tried",
             Correct and then Offset = -90 * Second);
      Refused (P, At_Time (6_001), Offset);
      Check ("polling: after a refusal, ask again soon",
             Next_Event (P) = At_Time (6_003));
      Start_Round (P, At_Time (6_003), False, Servers, Slots);
      Answer (1, -90 * Second + 50 * Millisecond);
      Answer (2, -90 * Second);
      Finish_Round (P, At_Time (6_004), True, Correct, Offset);
      Check ("polling: the refused offset isn't tried again",
             not Correct);
      Start_Round (P, At_Time (6_100), False, Servers, Slots);
      Answer (1, 2 * Second);
      Answer (2, 2 * Second);
      Finish_Round (P, At_Time (6_101), True, Correct, Offset);
      Check ("polling: a different offset is",
             Correct and then Offset = 2 * Second);
      Start_Round (P, At_Time (8_000), False, Servers, Slots);
      Answer (1, -90 * Second);
      Answer (2, -90 * Second);
      Finish_Round (P, At_Time (8_001), True, Correct, Offset);
      Check ("polling: and after that, the refused one again", Correct);

      --  Rounds go round the list (#2342): four dead servers from the
      --  network don't keep the defaults from being asked.

      Start (P, At_Time (10_000));
      Set_Servers (P, (To_Name ("n1"), To_Name ("n2"), To_Name ("n3"),
                       To_Name ("n4"), To_Name ("d1"), To_Name ("d2"),
                       To_Name ("d3"), To_Name ("d4")));
      Start_Round (P, At_Time (10_000), False, Servers, Slots);
      Check ("polling: the first round asks the first four",
             Slots = 4 and then Servers = (1, 2, 3, 4));
      Finish_Round (P, At_Time (10_002), False, Correct, Offset);
      Start_Round (P, At_Time (10_004), False, Servers, Slots);
      Check ("polling: after no answer, the next four",
             Slots = 4 and then Servers = (5, 6, 7, 8));
      Answer (1, 3 * Second);
      Answer (2, 3 * Second);
      Finish_Round (P, At_Time (10_005), False, Correct, Offset);
      Check ("polling: the defaults set the clock",
             Correct and then Offset = 3 * Second);
      Start_Round (P, At_Time (11_100), False, Servers, Slots);
      Check ("polling: after agreement, the first four again",
             Slots = 4 and then Servers = (1, 2, 3, 4));
      Finish_Round (P, At_Time (11_102), False, Correct, Offset);
      Start_Round (P, At_Time (11_104), True, Servers, Slots);
      Check ("polling: a trusted clock goes round past those asked",
             Slots = 4 and then Servers = (5, 6, 7, 8));
      Finish_Round (P, At_Time (11_106), True, Correct, Offset);
      Start_Round (P, At_Time (11_110), False, Servers, Slots);
      Finish_Round (P, At_Time (11_112), False, Correct, Offset);
      Set_Servers (P, (To_Name ("n1"), To_Name ("n2"), To_Name ("n3")));
      Start_Round (P, At_Time (11_200), False, Servers, Slots);
      Check ("polling: a shorter list starts from the first",
             Slots = 3 and then Servers (1 .. 3) = (1, 2, 3));
      Finish_Round (P, At_Time (11_202), False, Correct, Offset);

      --  A call that fails in the middle of a round (#2342).

      Start (P, At_Time (20_000));
      Set_Servers (P, (To_Name ("a"), To_Name ("b")));
      Start_Round (P, At_Time (20_000), False, Servers, Slots);
      Answer (1, 7 * Second);
      Answer (2, 7 * Second);
      Retry (P, At_Time (20_001));
      Check ("polling: a failed call ends the round, to retry soon",
             not In_Round (P) and then Next_Event (P) = At_Time (20_003));
      Start_Round (P, At_Time (20_003), False, Servers, Slots);
      Answer (1, 7 * Second);
      Answer (2, 7 * Second);
      Finish_Round (P, At_Time (20_004), False, Correct, Offset);
      Check ("polling: and the next round corrects",
             Correct and then Offset = 7 * Second);
      Retry (P, At_Time (20_004));
      Check ("polling: a correction that failed is tried again soon",
             Next_Event (P) = At_Time (20_006));
      Refused (P, At_Time (20_006), 7 * Second);
      Start_Round (P, At_Time (20_010), False, Servers, Slots);
      Retry (P, At_Time (20_011));
      Start_Round (P, At_Time (20_100), False, Servers, Slots);
      Answer (1, 7 * Second);
      Answer (2, 7 * Second);
      Finish_Round (P, At_Time (20_101), False, Correct, Offset);
      Check ("polling: a failed call keeps a refusal", not Correct);

      --  A restore starts each server's interval again (#2342).

      Start (P, At_Time (30_000));
      Set_Servers (P, (To_Name ("a"), To_Name ("b"), To_Name ("c"),
                       To_Name ("d")));
      Start_Round (P, At_Time (30_000), True, Servers, Slots);
      Kiss (1, Kiss_Rate);
      Finish_Round (P, At_Time (30_002), True, Correct, Offset);
      Restored (P, At_Time (31_000));
      Start_Round (P, At_Time (31_000), True, Servers, Slots);
      Finish_Round (P, At_Time (31_002), True, Correct, Offset);
      Start_Round (P, At_Time (31_070), True, Servers, Slots);
      Check ("polling: a restore undoes RATE",
             Slots = 4 and then Servers (1) = 1);
      Finish_Round (P, At_Time (31_072), True, Correct, Offset);
   end Test_Polling;

   ---------------------
   -- Test_Rejections --
   ---------------------

   procedure Test_Rejections is
      Good : constant Octets :=
               Reply_Packet (Received => Server_Time (Era_Offset + 10),
                             Sent     => Server_Time (Era_Offset + 10));

      Shifted : constant Octets (101 .. 100 + Packet_Size) := Good;

      function Kind_Of (Data : Octets) return Reply_Kind
      is (Parse (Data, Nonce, At_Second (10), At_Second (10)).Kind);

   begin
      Check ("reply: a good one is usable", Kind_Of (Good) = Usable);
      Check ("reply: too short",
             Kind_Of (Good (1 .. Packet_Size - 1)) = Too_Short);
      Check ("reply: longer is fine (extension fields)",
             Kind_Of (Good & Octets'(1 .. 20 => 0)) = Usable);
      Check ("reply: anywhere in its array", Kind_Of (Shifted) = Usable);
      Check ("reply: client mode",
             Kind_Of (Reply_Packet (Mode => 3, Sent => 1)) = Not_Server);
      Check ("reply: broadcast mode",
             Kind_Of (Reply_Packet (Mode => 5, Sent => 1)) = Not_Server);
      Check ("reply: another nonce",
             Kind_Of (Reply_Packet (Origin => Nonce - 1, Sent => 1))
             = Other_Request);
      Check ("reply: stratum 16",
             Kind_Of (Reply_Packet (Stratum => 16, Sent => 1))
             = Bad_Stratum);
      Check ("reply: stratum 200",
             Kind_Of (Reply_Packet (Stratum => 200, Sent => 1))
             = Bad_Stratum);
      Check ("reply: stratum 15 is fine",
             Parse (Reply_Packet (Stratum => 15,
                                  Received => Server_Time (Era_Offset),
                                  Sent     => Server_Time (Era_Offset)),
                    Nonce, 0, 0).Kind = Usable);
      Check ("reply: leap indicator 3",
             Kind_Of (Reply_Packet (Leap => 3, Sent => 1))
             = Unsynchronised);
      Check ("reply: a leap second coming is fine",
             Parse (Reply_Packet (Leap => 1,
                                  Received => Server_Time (Era_Offset),
                                  Sent     => Server_Time (Era_Offset)),
                    Nonce, 0, 0).Kind = Usable);
      Check ("reply: no transmit time",
             Kind_Of (Reply_Packet (Sent => 0)) = No_Transmit_Time);
      Check ("reply: version 3 is fine",
             Parse (Reply_Packet (Version  => 3,
                                  Received => Server_Time (Era_Offset),
                                  Sent     => Server_Time (Era_Offset)),
                    Nonce, 0, 0).Kind = Usable);
   end Test_Rejections;

   ------------------
   -- Test_Request --
   ------------------

   procedure Test_Request is
      Data     : Octets (5 .. 52);
      Expected : Octets (1 .. Packet_Size) := (others => 0);
   begin
      Put_Request (Data, Nonce);
      Expected (1) := 16#23#;
      Expected (41 .. 48) :=
        (16#01#, 16#23#, 16#45#, 16#67#, 16#89#, 16#AB#, 16#CD#, 16#EF#);
      Check ("request: client mode, version 4, the nonce",
             Data = Expected);
   end Test_Request;

   ----------------------
   -- Test_Round_Trips --
   ----------------------

   procedure Test_Round_Trips is

      --  The server takes 1 ms between receiving at second 10 and
      --  replying, its clock 5 s ahead of the local one.

      Server_In  : constant Timestamp := Server_Time (Era_Offset + 15);
      Server_Out : constant Timestamp :=
                     Server_In + Timestamp (2 ** 32 / 1000);
      Data       : constant Octets :=
                     Reply_Packet (Received => Server_In,
                                   Sent     => Server_Out);

      function Answer (Out_Time : Nanoseconds) return Reply
      is (Parse (Data, Nonce,
                 Sent     => At_Second (10),
                 Received => At_Second (10) + Real_Time (Out_Time)));

   begin
      Check ("round trip: 21 ms out, 20 on the way",
             Answer (21 * Millisecond).Kind = Usable
             and then Near (Answer (21 * Millisecond).Round_Trip,
                            20 * Millisecond, 2));
      Check ("round trip: the offset",
             Near (Answer (21 * Millisecond).Offset,
                   5 * Second - 10 * Millisecond, 2));
      Check ("round trip: no local time out is taken as 0",
             Answer (0).Kind = Usable
             and then Answer (0).Round_Trip = 0);
      Check ("round trip: a second on the way is fine",
             Answer (Second + Millisecond).Kind = Usable);
      Check ("round trip: two seconds is too slow",
             Answer (2 * Second).Kind = Too_Slow);
      Check ("round trip: the local clock going back",
             Parse (Data, Nonce,
                    Sent     => At_Second (10),
                    Received => At_Second (9)).Kind = Too_Slow);
      Check ("round trip: centuries out",
             Parse (Data, Nonce,
                    Sent     => 0,
                    Received => 2 ** 62).Kind = Too_Slow);
   end Test_Round_Trips;

   --------------------
   -- Test_Selection --
   --------------------

   procedure Test_Selection is

      function S
        (Offset_Ms : Nanoseconds;
         Trip      : Nanoseconds := 10 * Millisecond)
         return Sample
      is ((Offset => Offset_Ms * Millisecond, Round_Trip => Trip));

      None : constant Sample_Array (1 .. 0) := (others => <>);

   begin
      Check ("agree: within 100 ms", Agree (S (0, 0), S (100, 0)));
      Check ("agree: not beyond it",
             not Agree (S (0, 0),
                        (Offset => 100 * Millisecond + 1, Round_Trip => 0)));
      Check ("agree: half the round trips widen it",
             Agree (S (0, 1), (Offset => 100 * Millisecond + 1,
                               Round_Trip => 1)));
      Check ("agree: exactly half, not rounded",
             not Agree (S (0, 1), (Offset => 100 * Millisecond + 1,
                                   Round_Trip => 0)));
      Check ("agree: slow replies, wider",
             Agree (S (0, 400 * Millisecond), S (300, 400 * Millisecond))
             and then not Agree (S (0, 0), S (300, 0)));

      declare
         Item : constant Choice := Choose ((S (10), S (30), S (20)));
      begin
         Check ("choose: three agree, the median",
                Item.Agreed and then Item.Count = 3
                and then Item.Offset = 20 * Millisecond);
      end;

      declare
         Item : constant Choice :=
                  Choose ((S (14), S (5_000), S (10), S (12)));
      begin
         Check ("choose: one outlier dropped",
                Item.Agreed and then Item.Count = 3
                and then Item.Offset = 12 * Millisecond);
      end;

      declare
         Item : constant Choice := Choose ((S (10), S (20)));
      begin
         Check ("choose: two, their mean",
                Item.Agreed and then Item.Count = 2
                and then Item.Offset = 15 * Millisecond);
      end;

      declare
         Item : constant Choice :=
                  Choose ((S (0), S (1_000), S (5), S (1_005)));
      begin
         Check ("choose: two pairs that disagree, no agreement",
                not Item.Agreed and then Item.Count = 2);
      end;

      declare
         Item : constant Choice :=
                  Choose ((S (0, 0), S (80, 0), S (160, 0)));
      begin
         Check ("choose: a chain, two sets of two, no agreement",
                not Item.Agreed and then Item.Count = 2);
      end;

      declare
         Item : constant Choice :=
                  Choose ((S (0, 0), S (80, 0), S (160, 0), S (120, 0)));
      begin
         Check ("choose: the chain with a fourth that settles it",
                Item.Agreed and then Item.Count = 3
                and then Item.Offset = 120 * Millisecond);
      end;

      declare
         Item : constant Choice := Choose ((1 => S (10)));
      begin
         Check ("choose: one server, no agreement",
                not Item.Agreed and then Item.Count = 1);
      end;

      Check ("choose: no servers", not Choose (None).Agreed
             and then Choose (None).Count = 0);

      declare
         Item : constant Choice := Choose ((S (-30), S (-10), S (-20)));
      begin
         Check ("choose: behind, the median",
                Item.Agreed and then Item.Offset = -20 * Millisecond);
      end;

      declare
         Item : constant Choice :=
                  Choose ((S (7), S (7), S (7), S (7),
                           S (8), S (8), S (8), S (9)));
      begin
         Check ("choose: eight, the mean of the middle two",
                Item.Agreed and then Item.Count = 8
                and then Item.Offset = 7_500_000);
      end;
   end Test_Selection;

   -----------------------
   -- Test_Server_Lists --
   -----------------------

   procedure Test_Server_Lists is
      use NTP.Polling;
      LF    : constant Character := ASCII.LF;
      Names : Name_Array (1 .. 3);
      Count : Natural;
      Long  : constant String (1 .. Max_Name_Length + 1) := (others => 'a');
      Most  : constant String (1 .. Max_Name_Length) := (others => 'b');
   begin
      NTP.Server_Lists.Parse ("", Names, Count);
      Check ("server list: an empty file has no names", Count = 0);

      NTP.Server_Lists.Parse
        ("# The default servers" & LF & LF & "  0.pool.ntp.org  " & LF
         & ASCII.HT & "1.pool.ntp.org # the second" & ASCII.CR & LF
         & "time.example",
         Names, Count);
      Check ("server list: names, comments and blanks",
             Count = 3
             and then Image (Names (1)) = "0.pool.ntp.org"
             and then Image (Names (2)) = "1.pool.ntp.org"
             and then Image (Names (3)) = "time.example");

      NTP.Server_Lists.Parse
        ("a b" & LF & "#c" & LF & Long & LF & Most & LF, Names, Count);
      Check ("server list: two words, or too long, aren't a name",
             Count = 1 and then Image (Names (1)) = Most);

      NTP.Server_Lists.Parse
        ("w" & LF & "x" & LF & "y" & LF & "z" & LF, Names, Count);
      Check ("server list: as many as there is room for",
             Count = 3 and then Image (Names (3)) = "y");

      NTP.Server_Lists.Parse ("only" & ASCII.CR & LF, Names, Count);
      Check ("server list: a CRLF line",
             Count = 1 and then Image (Names (1)) = "only");

      NTP.Server_Lists.Parse
        ("10.0.2.2:41231" & LF & "time.example:123" & LF & "x:0" & LF
         & "y:65536" & LF & ":5" & LF & "z:" & LF & "a:1:2" & LF
         & "b:1x" & LF & "c:65535" & LF,
         Names, Count);
      Check ("server list: ports from 1 to 65535",
             Count = 3
             and then Image (Names (1)) = "10.0.2.2:41231"
             and then Image (Names (2)) = "time.example:123"
             and then Image (Names (3)) = "c:65535");

      Check ("server list: a server's host and port",
             NTP.Server_Lists.Host ("10.0.2.2:41231") = "10.0.2.2"
             and then NTP.Server_Lists.Port ("10.0.2.2:41231") = 41231
             and then NTP.Server_Lists.Host ("time.example")
                        = "time.example"
             and then NTP.Server_Lists.Port ("time.example") = 123);

      Check ("server list: whole lines of a cut list",
             NTP.Server_Lists.Whole_Lines ("a" & LF & "b" & LF & "cu")
               = "a" & LF & "b" & LF
             and then NTP.Server_Lists.Whole_Lines ("a" & LF) = "a" & LF
             and then NTP.Server_Lists.Whole_Lines ("abc") = ""
             and then NTP.Server_Lists.Whole_Lines ("") = "");

      Check ("server list: the first bad line",
             NTP.Server_Lists.First_Bad_Line ("") = 0
             and then NTP.Server_Lists.First_Bad_Line
               ("# servers" & LF & LF & "a:1 # one" & LF & "b") = 0
             and then NTP.Server_Lists.First_Bad_Line
               ("a" & LF & "b c" & LF & "d:0") = 2
             and then NTP.Server_Lists.First_Bad_Line
               ("a" & LF & "b" & LF & "d:0") = 3);
   end Test_Server_Lists;

begin
   Test_Request;
   Test_Captured;
   Test_Rejections;
   Test_Kisses;
   Test_Round_Trips;
   Test_Era;
   Test_Selection;
   Test_Polling;
   Test_Server_Lists;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_NTP;
