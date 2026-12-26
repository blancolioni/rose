with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;

with NTP;                        use NTP;
with NTP.Packets;                use NTP.Packets;
with NTP.Selection;              use NTP.Selection;

procedure Test_NTP is

   --  The tests of the NTP client's protocol code (#1881), run on the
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

   procedure Test_Rejections;

   procedure Test_Request;

   procedure Test_Round_Trips;

   procedure Test_Selection;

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

begin
   Test_Request;
   Test_Captured;
   Test_Rejections;
   Test_Kisses;
   Test_Round_Trips;
   Test_Era;
   Test_Selection;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_NTP;
