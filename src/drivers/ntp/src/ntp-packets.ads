package NTP.Packets is

   pragma Pure;

   --  NTP packets (RFC 5905, section 7.3): a client's request, and the
   --  server's reply to it, checked as ADR 0072, section 7 says. A reply
   --  comes from the network, so Parse copes with any input.

   Packet_Size : constant := 48;
   --  A packet with no extension fields and no authenticator.

   Max_Round_Trip : constant Nanoseconds := Second;
   --  A reply that took longer than this is refused (ADR 0072, section
   --  7): its offset could be wrong by half of it.

   procedure Put_Request
     (Data  : out Octets;
      Nonce : Timestamp)
     with Pre => Data'Length = Packet_Size and then Nonce /= 0;
   --  A request in client mode, version 4. Every field is zero but the
   --  transmit timestamp, which is Nonce: random bits, not the time
   --  (ADR 0072, section 8). The reply carries them back as its origin
   --  timestamp.

   type Reply_Kind is
     (Usable,           --  Offset and Round_Trip are set.
      Too_Short,        --  Shorter than a packet.
      Not_Server,       --  Its mode isn't 4 (server).
      Other_Request,    --  Its origin timestamp isn't the nonce sent.
      Kiss_Rate,        --  Kiss-o'-Death RATE: ask less often.
      Kiss_Deny,        --  Kiss-o'-Death DENY or RSTR: stop asking.
      Kiss_Other,       --  Any other Kiss-o'-Death.
      Bad_Stratum,      --  Stratum 16 (unsynchronised) or more.
      Unsynchronised,   --  Leap indicator 3: the server isn't set.
      No_Transmit_Time, --  A transmit timestamp of zero.
      Too_Slow);        --  A round trip over Max_Round_Trip, or one the
                        --  local clock went back during.

   subtype Kiss_Kind is Reply_Kind range Kiss_Rate .. Kiss_Other;

   type Reply is
      record
         Kind       : Reply_Kind := Too_Short;
         Stratum    : Natural := 0;
         Offset     : Nanoseconds := 0;
         Round_Trip : Nanoseconds := 0;
      end record;
   --  Offset is what to add to the local clock to match the server's,
   --  and Round_Trip the time the request and reply spent on the way,
   --  from 0 to Max_Round_Trip (RFC 5905, section 8). |Offset| is less
   --  than Max_Offset.

   function Parse
     (Data     : Octets;
      Nonce    : Timestamp;
      Sent     : Real_Time;
      Received : Real_Time)
      return Reply;
   --  The reply in Data to the request whose nonce was Nonce, sent at
   --  local time Sent and answered at Received. The checks are made in
   --  the order of Reply_Kind, so that a reply that doesn't carry Nonce
   --  is Other_Request, even if it is a Kiss-o'-Death.

   function To_Timestamp (Time : Real_Time) return Timestamp;
   --  Time in NTP's format, in whichever 136-year era it falls.

   function Difference (Left, Right : Timestamp) return Nanoseconds;
   --  Left - Right, rounded to the nearest nanosecond. The difference
   --  is taken modulo 2 ** 64 and read as signed, so it is right across
   --  an era boundary, as long as the two are within 68 years of each
   --  other.

end NTP.Packets;
