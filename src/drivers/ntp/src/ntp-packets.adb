package body NTP.Packets is

   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Offset;

   NTP_Era_Offset : constant := 2_208_988_800;
   --  The seconds from 1900, NTP's epoch, to 1970, Rose's.

   Nanoseconds_Per_Second : constant := 1_000_000_000;

   Mode_Client  : constant := 3;
   Mode_Server  : constant := 4;
   Version      : constant := 4;
   Leap_Unknown : constant := 3;
   Max_Stratum  : constant := 15;

   Reference_Id_Offset : constant := 12;
   Origin_Offset       : constant := 24;
   Receive_Offset      : constant := 32;
   Transmit_Offset     : constant := 40;
   --  Where the fields this package reads start in a packet.

   function Get_64
     (Data  : Octets;
      First : Index)
      return Timestamp
     with Pre => First >= Data'First and then First <= Data'Last - 7;
   --  The big-endian 64 bits at Data (First .. First + 7).

   function Kiss_Code
     (Data  : Octets;
      First : Index)
      return String
     with Pre => First >= Data'First and then First <= Data'Last - 3,
          Post => Kiss_Code'Result'Length = 4;
   --  The four ASCII characters of a Kiss-o'-Death's reference id.

   function Signed (Value : Interfaces.Unsigned_64) return Nanoseconds;
   --  Value read as a two's complement signed number.

   ----------------
   -- Difference --
   ----------------

   function Difference (Left, Right : Timestamp) return Nanoseconds is
      use Interfaces;
      Raw       : constant Unsigned_64 := Unsigned_64 (Left - Right);
      Negative  : constant Boolean := Raw >= 2 ** 63;
      Magnitude : constant Unsigned_64 :=
                    (if Negative then (not Raw) + 1 else Raw);
      Seconds   : constant Unsigned_64 := Magnitude / 2 ** 32;
      Fraction  : constant Unsigned_64 := Magnitude mod 2 ** 32;
      Result    : constant Nanoseconds :=
                    Nanoseconds (Seconds) * Second
                    + Nanoseconds
                        ((Fraction * Nanoseconds_Per_Second + 2 ** 31)
                         / 2 ** 32);
   begin
      return (if Negative then -Result else Result);
   end Difference;

   ------------
   -- Get_64 --
   ------------

   function Get_64
     (Data  : Octets;
      First : Index)
      return Timestamp
   is
      Result : Timestamp := 0;
   begin
      for I in First .. First + 7 loop
         Result := Result * 256 + Timestamp (Data (I));
      end loop;
      return Result;
   end Get_64;

   ---------------
   -- Kiss_Code --
   ---------------

   function Kiss_Code
     (Data  : Octets;
      First : Index)
      return String
   is
      Result : String (1 .. 4);
   begin
      for I in Result'Range loop
         Result (I) :=
           Character'Val (Data (First + Index (I) - 1));
      end loop;
      return Result;
   end Kiss_Code;

   -----------
   -- Parse --
   -----------

   function Parse
     (Data     : Octets;
      Nonce    : Timestamp;
      Sent     : Real_Time;
      Received : Real_Time)
      return Reply
   is
   begin
      if Data'Length < Packet_Size then
         return (Kind => Too_Short, others => <>);
      end if;

      declare
         First   : constant Index := Data'First;
         Leap    : constant Octet := Data (First) / 64;
         Mode    : constant Octet := Data (First) mod 8;
         Stratum : constant Natural := Natural (Data (First + 1));
      begin
         if Mode /= Mode_Server then
            return (Kind => Not_Server, Stratum => Stratum, others => <>);
         elsif Get_64 (Data, First + Origin_Offset) /= Nonce then
            return (Kind    => Other_Request,
                    Stratum => Stratum,
                    others  => <>);
         elsif Stratum = 0 then
            declare
               Code : constant String :=
                        Kiss_Code (Data, First + Reference_Id_Offset);
            begin
               return (Kind    =>
                         (if Code = "RATE" then Kiss_Rate
                          elsif Code = "DENY" or else Code = "RSTR"
                          then Kiss_Deny
                          else Kiss_Other),
                       Stratum => 0,
                       others  => <>);
            end;
         elsif Stratum > Max_Stratum then
            return (Kind => Bad_Stratum, Stratum => Stratum, others => <>);
         elsif Leap = Leap_Unknown then
            return (Kind    => Unsynchronised,
                    Stratum => Stratum,
                    others  => <>);
         end if;

         declare
            Server_Received : constant Timestamp :=
                                Get_64 (Data, First + Receive_Offset);
            Server_Sent     : constant Timestamp :=
                                Get_64 (Data, First + Transmit_Offset);
            Local           : constant Nanoseconds :=
                                Signed
                                  (Interfaces.Unsigned_64
                                     (Received - Sent));
            Round_Trip      : Nanoseconds;
         begin
            if Server_Sent = 0 then
               return (Kind    => No_Transmit_Time,
                       Stratum => Stratum,
                       others  => <>);
            end if;

            --  A local round trip below zero means the clock went back
            --  while the request was out; one beyond Max_Offset is far
            --  too slow, and is refused before it can overflow.

            if Local < 0 or else Local > Max_Offset then
               return (Kind => Too_Slow, Stratum => Stratum, others => <>);
            end if;

            --  The server's own time between receiving and replying is
            --  taken off. With the clock's ticks of 10 ms, the local round
            --  trip can be shorter than that, and the round trip is then
            --  taken as 0, as RFC 5905 takes it as its precision.

            Round_Trip :=
              Local - Difference (Server_Sent, Server_Received);
            if Round_Trip < 0 then
               Round_Trip := 0;
            end if;

            if Round_Trip > Max_Round_Trip then
               return (Kind => Too_Slow, Stratum => Stratum, others => <>);
            end if;

            return (Kind       => Usable,
                    Stratum    => Stratum,
                    Offset     =>
                      (Difference (Server_Received, To_Timestamp (Sent))
                       + Difference (Server_Sent, To_Timestamp (Received)))
                       / 2,
                    Round_Trip => Round_Trip);
         end;
      end;
   end Parse;

   -----------------
   -- Put_Request --
   -----------------

   procedure Put_Request
     (Data  : out Octets;
      Nonce : Timestamp)
   is
      Rest : Timestamp := Nonce;
   begin
      Data := (others => 0);
      Data (Data'First) := Version * 8 + Mode_Client;
      for I in reverse 0 .. Index (7) loop
         Data (Data'First + Transmit_Offset + I) := Octet (Rest mod 256);
         Rest := Rest / 256;
      end loop;
   end Put_Request;

   ------------
   -- Signed --
   ------------

   function Signed (Value : Interfaces.Unsigned_64) return Nanoseconds is
      use Interfaces;
   begin
      if Value < 2 ** 63 then
         return Nanoseconds (Value);
      else
         return -Nanoseconds (not Value) - 1;
      end if;
   end Signed;

   ------------------
   -- To_Timestamp --
   ------------------

   function To_Timestamp (Time : Real_Time) return Timestamp is
      use Interfaces;
      Seconds  : constant Unsigned_64 :=
                   Unsigned_64 (Time) / Nanoseconds_Per_Second;
      Fraction : constant Unsigned_64 :=
                   Unsigned_64 (Time) mod Nanoseconds_Per_Second;
   begin
      return Timestamp
        (((Seconds + NTP_Era_Offset) mod 2 ** 32) * 2 ** 32
         + Fraction * 2 ** 32 / Nanoseconds_Per_Second);
   end To_Timestamp;

end NTP.Packets;
