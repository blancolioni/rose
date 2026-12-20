with Net.IPv4;

package body Net.Connections is

   use type Interfaces.Unsigned_64;
   use Net.TCP;

   Ephemeral_Count : constant := Last_Ephemeral - First_Ephemeral + 1;

   No_Data : constant Octets (1 .. 0) := (others => 0);

   ACK_Only : constant Control_Bits := (ACK => True, others => False);
   RST_ACK  : constant Control_Bits := (RST | ACK => True, others => False);

   --  The sequence space of a connection's send side.

   function Data_Start (C : Connection) return Sequence_Number
   is (C.SND_UNA + (if C.SYN_Acked then 0 else 1));
   --  The sequence number of the first byte in the send buffer.

   function Flight (C : Connection) return Natural
   is (Natural (C.SND_NXT - C.SND_UNA));
   --  What has been sent and not acknowledged, counting a SYN or FIN.

   function Sent_Data (C : Connection) return Natural;
   --  The bytes of the send buffer that have been sent.

   function Unsent (C : Connection) return Natural
   is (C.Send_Count - Sent_Data (C));

   function Current_Window (C : Connection) return Natural
   is (if At_Or_Before (C.RCV_NXT, C.RCV_ADV)
       then Natural (C.RCV_ADV - C.RCV_NXT) else 0);
   --  The receive window last sent, from RCV.NXT.

   function Window_Step return Natural
   is (Natural'Min (Buffer_Size / 2, Max_Segment_Size));
   --  How much the window must grow before it is moved, so that the far
   --  end isn't asked for small segments (RFC 9293, section 3.8.6.2.2).

   function Would_Open (C : Connection) return Boolean
   is (Buffer_Size - C.Recv_Count >= Current_Window (C) + Window_Step);

   function Initial_Window (MSS : Natural) return Natural
   is (if MSS > 2_190 then 2 * MSS
       elsif MSS > 1_095 then 3 * MSS
       else 4 * MSS);
   --  RFC 5681, section 3.1.

   function Peer_MSS (H : Header) return Natural
   is (if H.MSS = 0 then Default_MSS
       else Natural'Max (Min_Segment_Size,
                         Natural'Min (H.MSS, Max_Segment_Size)));

   function Advertise (C : in out Connection) return Natural;
   --  The window to send, which moves RCV.ADV.

   function Allocate (Item : in out Connections) return Connection_Id;
   --  A free slot, or the Time_Wait slot that would end first, freed;
   --  or No_Connection.

   procedure Duplicate_Ack
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id);

   procedure Enter_Time_Wait
     (C   : in out Connection;
      Now : Time);

   procedure Establish
     (Item : in out Connections;
      Id   : Valid_Connection_Id);

   procedure Fail
     (Item       : in out Connections;
      Now        : Time;
      Id         : Valid_Connection_Id;
      Kind       : Failure_Kind;
      Send_Reset : Boolean);
   --  End the connection: an owned one is kept, Closed, with Kind as its
   --  failure, and the others are freed.

   function Find
     (Item        : Connections;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
      return Connection_Id;

   function Find_Listener
     (Item : Connections;
      Port : Port_Number)
      return Listener_Id;

   procedure Free
     (Item : in out Connections;
      Id   : Valid_Connection_Id);

   procedure Mark
     (Item : in out Connections;
      Id   : Valid_Connection_Id);
   --  The connection has changed.

   procedure New_Ack
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id;
      Ack  : Sequence_Number);
   --  Ack acknowledges something new.

   procedure Output
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id);
   --  Send what the windows allow, a FIN if one is due, and an
   --  acknowledgement if one is pending.

   function Port_In_Use
     (Item : Connections;
      Port : Port_Number)
      return Boolean;

   procedure Probe
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id);

   procedure Receive_SYN
     (Item     : in out Connections;
      Now      : Time;
      Listener : Valid_Listener_Id;
      Source   : IPv4_Address;
      H        : Header);
   --  A SYN for a listener's port, from a host that has no connection.

   procedure Segment_Arrives
     (Item    : in out Connections;
      Now     : Time;
      Id      : Valid_Connection_Id;
      H       : Header;
      Payload : Octets);
   --  RFC 9293, section 3.10.7.4, for every state but Syn_Sent.

   procedure Send_Data
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Seq    : Sequence_Number;
      Length : Natural;
      FIN    : Boolean);
   --  Send Length bytes from the send buffer, starting at Seq.

   procedure Send_Reset_For
     (Item           : in out Connections;
      Now            : Time;
      Remote         : IPv4_Address;
      H              : Header;
      Payload_Length : Natural);
   --  Answer a segment that has no connection with a reset (RFC 9293,
   --  section 3.10.7.1).

   procedure Send_Segment
     (Item     : in out Connections;
      Now      : Time;
      Id       : Valid_Connection_Id;
      Seq      : Sequence_Number;
      Control  : Control_Bits;
      Offset   : Natural;
      Length   : Natural;
      With_MSS : Boolean);
   --  Send a segment with Length bytes of the send buffer, from Offset,
   --  acknowledging RCV.NXT if Control has ACK.

   procedure Syn_Sent_Arrives
     (Item           : in out Connections;
      Now            : Time;
      Id             : Valid_Connection_Id;
      H              : Header;
      Payload_Length : Natural);
   --  RFC 9293, section 3.10.7.3.

   procedure Timeout
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id);

   procedure Update_RTT
     (C      : in out Connection;
      Sample : Natural);
   --  RFC 6298, section 2.

   ---------------
   -- Abort_All --
   ---------------

   procedure Abort_All (Item : in out Connections) is
   begin
      for Id in Item.Table'Range loop
         if Item.Table (Id).In_Use then
            Fail (Item, 0, Id, Reset, Send_Reset => False);
         end if;
      end loop;

      for L of Item.Listeners loop
         L.Changed := False;
      end loop;
   end Abort_All;

   -----------------
   -- Add_Aborted --
   -----------------

   procedure Add_Aborted
     (Item        : in out Connections;
      Id          : Valid_Connection_Id;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
   is
   begin
      Item.Table (Id) :=
        (In_Use      => True,
         Owned       => True,
         Remote      => Remote,
         Remote_Port => Remote_Port,
         Local_Port  => Local_Port,
         others      => <>);
      Fail (Item, 0, Id, Reset, Send_Reset => False);
   end Add_Aborted;

   ---------------
   -- Advertise --
   ---------------

   function Advertise (C : in out Connection) return Natural is
      Window : constant Natural :=
        (if Would_Open (C) then Buffer_Size - C.Recv_Count
         else Current_Window (C));
   begin
      C.RCV_ADV := C.RCV_NXT + Sequence_Number (Window);
      return Window;
   end Advertise;

   --------------
   -- Allocate --
   --------------

   function Allocate (Item : in out Connections) return Connection_Id is
      Oldest : Connection_Id := No_Connection;
   begin
      for Id in Item.Table'Range loop
         if not Item.Table (Id).In_Use then
            return Id;
         elsif Item.Table (Id).State = Time_Wait
           and then (Oldest = No_Connection
                     or else Item.Table (Id).Close_At
                       < Item.Table (Oldest).Close_At)
         then
            Oldest := Id;
         end if;
      end loop;

      if Oldest /= No_Connection then
         Free (Item, Oldest);
      end if;
      return Oldest;
   end Allocate;

   -------------------
   -- Clear_Changed --
   -------------------

   procedure Clear_Changed (Item : in out Connections) is
   begin
      Item.Changed := False;
   end Clear_Changed;

   -----------
   -- Close --
   -----------

   procedure Close
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
   is
      C : Connection renames Item.Table (Id);
   begin
      case C.State is
         when Established | Close_Wait =>
            if C.Recv_Count > 0 then

               --  Data that will never be read: the far end is told at
               --  once, rather than shown an orderly close.

               Fail (Item, Now, Id, Reset, Send_Reset => True);
               Free (Item, Id);
               return;
            end if;

            C.Owned := False;
            C.FIN_Queued := True;
            C.Close_At := Now + Orphan_Timeout;
            C.State := (if C.State = Established then Fin_Wait_1
                        else Last_Ack);
            Output (Item, Now, Id);

         when Syn_Received =>
            Fail (Item, Now, Id, Reset, Send_Reset => True);
            Free (Item, Id);

         when others =>
            Free (Item, Id);
      end case;
   end Close;

   -----------------------
   -- Congestion_Window --
   -----------------------

   function Congestion_Window
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (Item.Table (Id).CWND);

   ------------
   -- Counts --
   ------------

   function Counts (Item : Connections) return Statistics is
   begin
      return Item.Stats;
   end Counts;

   -------------------
   -- Duplicate_Ack --
   -------------------

   procedure Duplicate_Ack
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
   is
      C : Connection renames Item.Table (Id);
   begin
      C.Dup_Acks := C.Dup_Acks + 1;

      if C.Dup_Acks = 3 and then not C.In_Recovery
        and then Before (C.Recover, C.SND_UNA)
      then

         --  Fast retransmit (RFC 5681, section 3.2): the first segment
         --  that hasn't been acknowledged is sent again, without waiting
         --  for the timer. Duplicates of what was sent before the last
         --  recovery or timeout are no sign of a new loss (RFC 6582,
         --  section 3.2, step 2), so the acknowledgement must have passed
         --  Recover first.

         C.SSTHRESH := Natural'Max (Flight (C) / 2, 2 * C.SND_MSS);
         if Sent_Data (C) > 0 then
            Send_Data
              (Item, Now, Id, C.SND_UNA,
               Natural'Min (C.SND_MSS, Sent_Data (C)), FIN => False);
         elsif C.FIN_Sent and then not C.FIN_Acked then
            Send_Segment
              (Item, Now, Id, C.SND_UNA,
               (FIN | ACK => True, others => False), 0, 0, False);
         end if;
         C.Timing := False;
         C.CWND := C.SSTHRESH + 3 * C.SND_MSS;
         C.In_Recovery := True;
         C.Recover := C.SND_MAX;
         C.Rewound := False;
         C.Retransmit_At := Now + Time (C.RTO);
         Item.Stats.Fast_Retransmits := Item.Stats.Fast_Retransmits + 1;

      elsif C.In_Recovery then
         C.CWND := C.CWND + C.SND_MSS;
      end if;
   end Duplicate_Ack;

   ---------------------
   -- Enter_Time_Wait --
   ---------------------

   procedure Enter_Time_Wait
     (C   : in out Connection;
      Now : Time)
   is
   begin
      C.State := Time_Wait;
      C.Close_At := Now + 2 * Max_Segment_Lifetime;
      C.Retransmit_At := Time'Last;
      C.Persist_At := Time'Last;
   end Enter_Time_Wait;

   ---------------
   -- Establish --
   ---------------

   procedure Establish
     (Item : in out Connections;
      Id   : Valid_Connection_Id)
   is
      C : Connection renames Item.Table (Id);
   begin
      C.State := Established;
      C.CWND :=
        (if C.SYN_Lost then C.SND_MSS else Initial_Window (C.SND_MSS));
      Mark (Item, Id);
      if C.Listener /= No_Listener then
         Item.Listeners (C.Listener).Changed := True;
      end if;
   end Establish;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Item       : in out Connections;
      Now        : Time;
      Id         : Valid_Connection_Id;
      Kind       : Failure_Kind;
      Send_Reset : Boolean)
   is
      C : Connection renames Item.Table (Id);
   begin
      if Send_Reset and then C.State /= Closed then
         Send_Segment (Item, Now, Id, C.SND_NXT, RST_ACK, 0, 0, False);
      end if;

      if C.Owned then
         C.State := Closed;
         C.Failure := Kind;
         C.Send_Count := 0;
         C.Recv_Count := 0;
         C.Retransmit_At := Time'Last;
         C.Persist_At := Time'Last;
         C.Close_At := Time'Last;
         Mark (Item, Id);
      else
         Free (Item, Id);
      end if;
   end Fail;

   -------------
   -- Failure --
   -------------

   function Failure
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Failure_Kind
   is (Item.Table (Id).Failure);

   ----------
   -- Find --
   ----------

   function Find
     (Item        : Connections;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number)
      return Connection_Id
   is
   begin
      for Id in Item.Table'Range loop
         declare
            C : Connection renames Item.Table (Id);
         begin
            if C.In_Use and then C.State /= Closed
              and then C.Local_Port = Local_Port
              and then C.Remote_Port = Remote_Port
              and then C.Remote = Remote
            then
               return Id;
            end if;
         end;
      end loop;
      return No_Connection;
   end Find;

   -------------------
   -- Find_Listener --
   -------------------

   function Find_Listener
     (Item : Connections;
      Port : Port_Number)
      return Listener_Id
   is
   begin
      for Id in Item.Listeners'Range loop
         if Item.Listeners (Id).Open
           and then Item.Listeners (Id).Port = Port
         then
            return Id;
         end if;
      end loop;
      return No_Listener;
   end Find_Listener;

   ----------
   -- Free --
   ----------

   procedure Free
     (Item : in out Connections;
      Id   : Valid_Connection_Id)
   is
   begin
      Item.Table (Id) := (others => <>);
   end Free;

   -----------------
   -- Has_Changed --
   -----------------

   function Has_Changed (Item : Connections) return Boolean is
   begin
      return Item.Changed;
   end Has_Changed;

   -----------------
   -- Has_Waiting --
   -----------------

   function Has_Waiting
     (Item : Connections;
      Id   : Valid_Listener_Id)
      return Boolean
   is
   begin
      return (for some C of Item.Table =>
                C.In_Use and then C.Listener = Id and then C.SYN_Acked);
   end Has_Waiting;

   ------------------
   -- Is_Listening --
   ------------------

   function Is_Listening
     (Item : Connections;
      Id   : Valid_Listener_Id)
      return Boolean
   is (Item.Listeners (Id).Open);

   --------------
   -- Is_Owned --
   --------------

   function Is_Owned
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Boolean
   is (Item.Table (Id).In_Use and then Item.Table (Id).Owned);

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Item : in out Connections;
      Port : Port_Number;
      Id   : out Listener_Id)
   is
   begin
      Id := No_Listener;
      if Find_Listener (Item, Port) /= No_Listener then
         return;
      end if;

      for L in Item.Listeners'Range loop
         if not Item.Listeners (L).Open then
            Item.Listeners (L) := (Open => True, Port => Port,
                                   Changed => False);
            Id := L;
            return;
         end if;
      end loop;
   end Listen;

   ---------------
   -- Listen_At --
   ---------------

   procedure Listen_At
     (Item : in out Connections;
      Id   : Valid_Listener_Id;
      Port : Port_Number)
   is
   begin
      Item.Listeners (Id) := (Open => True, Port => Port, Changed => False);
   end Listen_At;

   ----------------
   -- Local_Port --
   ----------------

   function Local_Port
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Port_Number
   is (Item.Table (Id).Local_Port);

   ----------
   -- Mark --
   ----------

   procedure Mark
     (Item : in out Connections;
      Id   : Valid_Connection_Id)
   is
   begin
      Item.Table (Id).Changed := True;
      Item.Changed := True;
   end Mark;

   -------------
   -- New_Ack --
   -------------

   procedure New_Ack
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id;
      Ack  : Sequence_Number)
   is
      C       : Connection renames Item.Table (Id);
      Total   : constant Natural := Natural (Ack - C.SND_UNA);
      FIN_Seq : constant Sequence_Number :=
        Data_Start (C) + Sequence_Number (C.Send_Count);
      Acked   : Natural := Total;
      Bytes   : Natural;
   begin
      if not C.SYN_Acked then
         C.SYN_Acked := True;
         Acked := Acked - 1;
      end if;

      if C.FIN_Sent and then not C.FIN_Acked
        and then At_Or_Before (FIN_Seq + 1, Ack)
      then
         C.FIN_Acked := True;
         Acked := Acked - 1;
      end if;

      Bytes := Natural'Min (Acked, C.Send_Count);
      if Bytes > 0 then
         C.Send_First := (C.Send_First + Bytes) mod Buffer_Size;
         C.Send_Count := C.Send_Count - Bytes;
         Mark (Item, Id);
      end if;

      C.SND_UNA := Ack;
      if Before (C.SND_NXT, Ack) then
         C.SND_NXT := Ack;
      end if;
      C.Retries := 0;
      C.Persist_Shift := 0;

      if C.Timing and then At_Or_Before (C.Timed_Seq, Ack) then
         Update_RTT
           (C, Natural (Time'Min (Now - C.Timed_At, Time (Max_RTO))));
         C.Timing := False;
      end if;

      if C.In_Recovery then
         if At_Or_Before (C.Recover, Ack) then

            --  Everything sent before recovery began has arrived.

            C.CWND := C.SSTHRESH;
            C.In_Recovery := False;
         elsif not C.Rewound then

            --  The first partial acknowledgement: the far end has the
            --  segment that was sent again, and dropped what followed it,
            --  so sending starts again from here (RFC 6582, section 3.2,
            --  for a receiver that keeps nothing out of order). Later
            --  ones acknowledge what was sent from here, which is still
            --  in flight.

            C.SND_NXT := C.SND_UNA;
            if not C.FIN_Acked then
               C.FIN_Sent := False;
            end if;
            C.Timing := False;
            C.Rewound := True;
         end if;
      elsif C.CWND < C.SSTHRESH then
         C.CWND := C.CWND + Natural'Min (Total, C.SND_MSS);
      else
         C.CWND := C.CWND + Natural'Max (1, C.SND_MSS * C.SND_MSS / C.CWND);
      end if;
      C.Dup_Acks := 0;

      --  After a partial acknowledgement, nothing is in flight until the
      --  caller's Output sends again, which sets the timer.

      C.Retransmit_At :=
        (if Flight (C) > 0 then Now + Time (C.RTO) else Time'Last);
   end New_Ack;

   -------------------
   -- Next_Deadline --
   -------------------

   function Next_Deadline (Item : Connections) return Time is
      Result : Time := Time'Last;
   begin
      for C of Item.Table loop
         if C.In_Use then
            Result := Time'Min (Result, C.Retransmit_At);
            Result := Time'Min (Result, C.Persist_At);
            Result := Time'Min (Result, C.Close_At);
         end if;
      end loop;
      return Result;
   end Next_Deadline;

   ----------
   -- Open --
   ----------

   procedure Open
     (Item        : in out Connections;
      Now         : Time;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Id          : out Connection_Id)
   is
      Start : constant Natural :=
        Natural (Item.Random.all mod Ephemeral_Count);
      Port  : Port_Number := 0;
   begin
      Id := Allocate (Item);
      if Id = No_Connection then
         return;
      end if;

      for I in 0 .. Ephemeral_Count - 1 loop
         declare
            Candidate : constant Port_Number :=
              Port_Number (First_Ephemeral + (Start + I) mod Ephemeral_Count);
         begin
            if not Port_In_Use (Item, Candidate) then
               Port := Candidate;
               exit;
            end if;
         end;
      end loop;

      if Port = 0 then
         Id := No_Connection;
         return;
      end if;

      declare
         C : Connection renames Item.Table (Id);
      begin
         C.In_Use := True;
         C.Owned := True;
         C.State := Syn_Sent;
         C.Remote := Remote;
         C.Remote_Port := Remote_Port;
         C.Local_Port := Port;
         C.ISS := Item.Random.all;
         C.SND_UNA := C.ISS;
         C.SND_NXT := C.ISS;
         C.SND_MAX := C.ISS;
         C.Recover := C.ISS;
      end;

      Output (Item, Now, Id);
   end Open;

   ------------
   -- Output --
   ------------

   procedure Output
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
   is
      C        : Connection renames Item.Table (Id);
      Sent_Any : Boolean := False;
   begin
      if not C.In_Use or else C.State = Closed then
         return;
      end if;

      if not C.SYN_Acked then
         if C.SND_NXT = C.SND_UNA
           and then C.State in Syn_Sent | Syn_Received
         then
            Send_Segment
              (Item, Now, Id, C.ISS,
               (SYN => True, ACK => C.State = Syn_Received,
                others => False),
               0, 0, With_MSS => True);
            C.SND_NXT := C.ISS + 1;
            if C.Retries = 0 then
               C.Timing := True;
               C.Timed_Seq := C.SND_NXT;
               C.Timed_At := Now;
            end if;
            Sent_Any := True;
         end if;

      elsif C.State /= Time_Wait then
         loop
            declare
               Waiting   : constant Natural := Unsent (C);
               Window    : constant Natural :=
                 Natural'Min (C.CWND, C.SND_WND);
               In_Flight : constant Natural := Flight (C);
               Usable    : constant Natural :=
                 (if Window > In_Flight then Window - In_Flight else 0);
               Length    : constant Natural :=
                 Natural'Min (Waiting, Natural'Min (C.SND_MSS, Usable));
               FIN       : constant Boolean :=
                 C.FIN_Queued and then Length = Waiting;
            begin
               exit when Length = 0;

               --  Sender's silly window avoidance (RFC 9293, section
               --  3.8.6.2.1): a short segment goes only if it is all
               --  that is waiting, or at least half the largest window
               --  the far end has offered.

               exit when Length < C.SND_MSS and then Length < Waiting
                 and then Length * 2 < C.Max_SND_WND;

               if not C.Timing and then C.SND_NXT = C.SND_MAX then
                  C.Timing := True;
                  C.Timed_Seq := C.SND_NXT + Sequence_Number (Length);
                  C.Timed_At := Now;
               end if;

               Send_Data (Item, Now, Id, C.SND_NXT, Length, FIN);
               C.SND_NXT := C.SND_NXT + Sequence_Number (Length)
                 + (if FIN then 1 else 0);
               C.FIN_Sent := C.FIN_Sent or else FIN;
               Sent_Any := True;
            end;
         end loop;

         if C.FIN_Queued and then not C.FIN_Sent and then Unsent (C) = 0
         then
            Send_Segment
              (Item, Now, Id, C.SND_NXT, (FIN | ACK => True, others => False),
               0, 0, False);
            C.SND_NXT := C.SND_NXT + 1;
            C.FIN_Sent := True;
            Sent_Any := True;
         end if;
      end if;

      if Before (C.SND_MAX, C.SND_NXT) then
         C.SND_MAX := C.SND_NXT;
      end if;

      if Sent_Any and then C.Retransmit_At = Time'Last then
         C.Retransmit_At := Now + Time (C.RTO);
      end if;

      if C.Ack_Pending then
         Send_Segment (Item, Now, Id, C.SND_NXT, ACK_Only, 0, 0, False);
      end if;

      --  With nothing in flight, nothing will be acknowledged to send
      --  more, so a closed window is probed (RFC 9293, section 3.8.6.1).

      if C.SYN_Acked and then C.State /= Time_Wait
        and then Unsent (C) > 0 and then Flight (C) = 0
      then
         if C.Persist_At = Time'Last then
            C.Persist_At := Now + Time
              (Natural'Min (Max_RTO, C.RTO * 2 ** C.Persist_Shift));
         end if;
      else
         C.Persist_At := Time'Last;
      end if;
   end Output;

   -----------------------
   -- Peer_Segment_Size --
   -----------------------

   function Peer_Segment_Size
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (Item.Table (Id).SND_MSS);

   -----------------
   -- Port_In_Use --
   -----------------

   function Port_In_Use
     (Item : Connections;
      Port : Port_Number)
      return Boolean
   is
   begin
      return (for some C of Item.Table =>
                C.In_Use and then C.Local_Port = Port)
        or else Find_Listener (Item, Port) /= No_Listener;
   end Port_In_Use;

   -----------
   -- Probe --
   -----------

   procedure Probe
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
   is
      C : Connection renames Item.Table (Id);
   begin
      C.Persist_At := Time'Last;
      if not C.SYN_Acked or else Unsent (C) = 0 or else Flight (C) > 0 then
         return;
      end if;

      --  Send what the window allows, even if it is short, or a byte
      --  past a closed one: the acknowledgement brings the window.

      declare
         Length : constant Natural :=
           (if C.SND_WND = 0 then 1
            else Natural'Min (Unsent (C),
                              Natural'Min (C.SND_WND, C.SND_MSS)));
      begin
         Send_Data (Item, Now, Id, C.SND_NXT, Length, FIN => False);
         C.SND_NXT := C.SND_NXT + Sequence_Number (Length);
      end;

      if Before (C.SND_MAX, C.SND_NXT) then
         C.SND_MAX := C.SND_NXT;
      end if;
      if C.Retransmit_At = Time'Last then
         C.Retransmit_At := Now + Time (C.RTO);
      end if;
      C.Persist_Shift := Natural'Min (C.Persist_Shift + 1, 6);
      Item.Stats.Window_Probes := Item.Stats.Window_Probes + 1;
   end Probe;

   -------------
   -- Receive --
   -------------

   overriding procedure Receive
     (Item        : in out Connections;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
      H      : Header;
      Parsed : Parse_Result;
   begin
      Item.Stats.Received := Item.Stats.Received + 1;

      if Destination = Broadcast_Address then
         Item.Stats.Unmatched := Item.Stats.Unmatched + 1;
         return;
      end if;

      Parse (Payload, Source, Destination, H, Parsed);
      if Parsed /= Valid then
         Item.Stats.Malformed := Item.Stats.Malformed + 1;
         return;
      end if;

      declare
         Data : Octets renames
           Payload (Payload'First + Index (H.Header_Length) .. Payload'Last);
         Id   : constant Connection_Id :=
           Find (Item, Source, H.Source_Port, H.Destination_Port);
      begin
         if Id = No_Connection then
            declare
               L : constant Listener_Id :=
                 Find_Listener (Item, H.Destination_Port);
            begin
               if L /= No_Listener and then H.Control.SYN
                 and then not H.Control.ACK and then not H.Control.RST
               then
                  Receive_SYN (Item, Now, L, Source, H);
               else
                  Item.Stats.Unmatched := Item.Stats.Unmatched + 1;
                  if not H.Control.RST then
                     Send_Reset_For (Item, Now, Source, H, Data'Length);
                  end if;
               end if;
            end;

         elsif Item.Table (Id).State = Syn_Sent then
            Syn_Sent_Arrives (Item, Now, Id, H, Data'Length);

         else
            Segment_Arrives (Item, Now, Id, H, Data);
         end if;
      end;
   end Receive;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Buffer : out Octets;
      Last   : out Index;
      Result : out Receive_Result)
   is
      C     : Connection renames Item.Table (Id);
      Count : Natural;
   begin
      Last := Buffer'First - 1;

      if C.Failure /= None then
         Result := Failed;
         return;
      elsif C.Recv_Count = 0 then
         Result := (if C.FIN_Received then End_Of_Stream else Empty);
         return;
      end if;

      Count := Natural (Index'Min (Index (C.Recv_Count), Buffer'Length));
      for I in 0 .. Count - 1 loop
         Buffer (Buffer'First + Index (I)) :=
           C.Recv_Data ((C.Recv_First + I) mod Buffer_Size);
      end loop;
      C.Recv_First := (C.Recv_First + Count) mod Buffer_Size;
      C.Recv_Count := C.Recv_Count - Count;
      Last := Buffer'First + Index (Count) - 1;
      Result := Data;

      --  The window has grown: say so, if it is worth it, or the far end
      --  may wait for a window it already has.

      if C.State in Established | Fin_Wait_1 | Fin_Wait_2
        and then Would_Open (C)
      then
         C.Ack_Pending := True;
         Output (Item, Now, Id);
      end if;
   end Receive;

   -----------------
   -- Receive_SYN --
   -----------------

   procedure Receive_SYN
     (Item     : in out Connections;
      Now      : Time;
      Listener : Valid_Listener_Id;
      Source   : IPv4_Address;
      H        : Header)
   is
      Waiting : Natural := 0;
      Id      : Connection_Id;
   begin
      for C of Item.Table loop
         if C.In_Use and then C.Listener = Listener then
            Waiting := Waiting + 1;
         end if;
      end loop;

      if Waiting >= Backlog then
         Item.Stats.Refused_SYNs := Item.Stats.Refused_SYNs + 1;
         return;
      end if;

      Id := Allocate (Item);
      if Id = No_Connection then
         Item.Stats.Refused_SYNs := Item.Stats.Refused_SYNs + 1;
         return;
      end if;

      declare
         C : Connection renames Item.Table (Id);
      begin
         C.In_Use := True;
         C.State := Syn_Received;
         C.Listener := Listener;
         C.Order := Item.Next_Order;
         Item.Next_Order := Item.Next_Order + 1;
         C.Remote := Source;
         C.Remote_Port := H.Source_Port;
         C.Local_Port := H.Destination_Port;
         C.ISS := Item.Random.all;
         C.SND_UNA := C.ISS;
         C.SND_NXT := C.ISS;
         C.SND_MAX := C.ISS;
         C.Recover := C.ISS;
         C.SND_MSS := Peer_MSS (H);
         C.SND_WND := Natural (H.Window);
         C.Max_SND_WND := C.SND_WND;
         C.SND_WL1 := H.Sequence;
         C.SND_WL2 := C.ISS;
         C.IRS := H.Sequence;
         C.RCV_NXT := H.Sequence + 1;
         C.RCV_ADV := C.RCV_NXT;
      end;

      Output (Item, Now, Id);
   end Receive_SYN;

   ------------
   -- Remote --
   ------------

   function Remote
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return IPv4_Address
   is (Item.Table (Id).Remote);

   -----------------
   -- Remote_Port --
   -----------------

   function Remote_Port
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Port_Number
   is (Item.Table (Id).Remote_Port);

   ----------------------------
   -- Retransmission_Timeout --
   ----------------------------

   function Retransmission_Timeout
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (Item.Table (Id).RTO);

   ---------------------
   -- Segment_Arrives --
   ---------------------

   procedure Segment_Arrives
     (Item    : in out Connections;
      Now     : Time;
      Id      : Valid_Connection_Id;
      H       : Header;
      Payload : Octets)
   is
      C       : Connection renames Item.Table (Id);
      Length  : constant Natural := Payload'Length;
      Seq     : constant Sequence_Number := H.Sequence;
      Seg_Len : constant Sequence_Number := Segment_Length (H, Length);
      Window  : constant Natural := Current_Window (C);

      function In_Window (S : Sequence_Number) return Boolean
      is (At_Or_Before (C.RCV_NXT, S)
          and then Before (S, C.RCV_NXT + Sequence_Number (Window)));

      --  RFC 9293, section 3.10.7.4, first: is the segment in the
      --  window? A segment that isn't can still carry a useful
      --  acknowledgement when the window is closed.

      Acceptable : constant Boolean :=
        (if Seg_Len = 0
         then (if Window = 0 then Seq = C.RCV_NXT else In_Window (Seq))
         else Window > 0
              and then (In_Window (Seq)
                        or else In_Window (Seq + Seg_Len - 1)));
      Ack_Usable : constant Boolean :=
        Acceptable or else (Window = 0 and then Seq = C.RCV_NXT);

   begin
      if not Ack_Usable then
         if not H.Control.RST then
            C.Ack_Pending := True;
            Output (Item, Now, Id);
         end if;
         return;
      end if;

      --  A reset is believed only at exactly RCV.NXT; one elsewhere in
      --  the window is answered with an acknowledgement, which a genuine
      --  sender answers with a reset at the right place (RFC 5961,
      --  section 3). A SYN is answered the same way (section 4).

      if H.Control.RST then
         if Seq = C.RCV_NXT then
            Fail (Item, Now, Id,
                  (if C.State = Syn_Received and then C.Owned then Refused
                   else Reset),
                  Send_Reset => False);
         else
            C.Ack_Pending := True;
            Output (Item, Now, Id);
         end if;
         return;
      end if;

      if H.Control.SYN then
         C.Ack_Pending := True;
         Output (Item, Now, Id);
         return;
      end if;

      if not H.Control.ACK then
         return;
      end if;

      declare
         Ack : constant Sequence_Number := H.Acknowledgement;
      begin
         if C.State = Syn_Received then
            if Before (C.SND_UNA, Ack) and then At_Or_Before (Ack, C.SND_MAX)
            then
               New_Ack (Item, Now, Id, Ack);
               Establish (Item, Id);
            else
               Send_Reset_For (Item, Now, C.Remote, H, Length);
               return;
            end if;

         elsif Before (C.SND_MAX, Ack) then

            --  It acknowledges something not yet sent.

            C.Ack_Pending := True;
            Output (Item, Now, Id);
            return;

         elsif Before (C.SND_UNA, Ack) then
            New_Ack (Item, Now, Id, Ack);

         elsif Ack = C.SND_UNA and then Length = 0
           and then not H.Control.FIN
           and then Natural (H.Window) = C.SND_WND
           and then Flight (C) > 0
         then
            Duplicate_Ack (Item, Now, Id);
         end if;

         if Before (C.SND_WL1, Seq)
           or else (C.SND_WL1 = Seq and then At_Or_Before (C.SND_WL2, Ack))
         then
            C.SND_WND := Natural (H.Window);
            C.Max_SND_WND := Natural'Max (C.Max_SND_WND, C.SND_WND);
            C.SND_WL1 := Seq;
            C.SND_WL2 := Ack;
         end if;

         if C.SND_WND = 0 then

            --  The far end is there, with its window closed: probing it
            --  goes on for as long as it answers.

            C.Retries := 0;
         end if;
      end;

      if C.FIN_Acked then
         case C.State is
            when Fin_Wait_1 =>
               C.State := Fin_Wait_2;
            when Closing =>
               Enter_Time_Wait (C, Now);
            when Last_Ack =>
               Free (Item, Id);
               return;
            when others =>
               null;
         end case;
      end if;

      --  The segment's text, from RCV.NXT, as much as the window holds.
      --  A segment that starts later is dropped, and the acknowledgement
      --  of RCV.NXT that answers it is a duplicate to the sender.

      if Acceptable and then Length > 0
        and then C.State in Established | Fin_Wait_1 | Fin_Wait_2
      then
         if Before (C.RCV_NXT, Seq) then
            Item.Stats.Out_Of_Order := Item.Stats.Out_Of_Order + 1;
         else
            declare
               Skip  : constant Natural := Natural (C.RCV_NXT - Seq);
               Count : constant Natural :=
                 (if Skip < Length
                  then Natural'Min (Length - Skip, Current_Window (C))
                  else 0);
            begin
               for I in 0 .. Count - 1 loop
                  C.Recv_Data
                    ((C.Recv_First + C.Recv_Count + I) mod Buffer_Size) :=
                    Payload (Payload'First + Index (Skip + I));
               end loop;
               C.Recv_Count := C.Recv_Count + Count;
               C.RCV_NXT := C.RCV_NXT + Sequence_Number (Count);
               if Count > 0 then
                  Mark (Item, Id);
               end if;
            end;
         end if;
         C.Ack_Pending := True;
      end if;

      --  A FIN counts once every byte before it has arrived.

      if Acceptable and then H.Control.FIN and then not C.FIN_Received
        and then Seq + Sequence_Number (Length) = C.RCV_NXT
      then
         C.RCV_NXT := C.RCV_NXT + 1;
         C.FIN_Received := True;
         C.Ack_Pending := True;
         Mark (Item, Id);

         case C.State is
            when Established =>
               C.State := Close_Wait;
            when Fin_Wait_1 =>
               if C.FIN_Acked then
                  Enter_Time_Wait (C, Now);
               else
                  C.State := Closing;
               end if;
            when Fin_Wait_2 =>
               Enter_Time_Wait (C, Now);
            when others =>
               null;
         end case;
      end if;

      Output (Item, Now, Id);
   end Segment_Arrives;

   ----------
   -- Send --
   ----------

   procedure Send
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Data   : Octets;
      Result : out Send_Result)
   is
      C : Connection renames Item.Table (Id);
   begin
      if C.Failure /= None
        or else C.State not in
          Syn_Sent | Syn_Received | Established | Close_Wait
      then
         Result := Failed;
      elsif Data'Length > Buffer_Size then
         Result := Too_Long;
      elsif Data'Length > Index (Buffer_Size - C.Send_Count) then
         Result := Full;
      else
         for I in 0 .. Natural (Data'Length) - 1 loop
            C.Send_Data
              ((C.Send_First + C.Send_Count + I) mod Buffer_Size) :=
              Data (Data'First + Index (I));
         end loop;
         C.Send_Count := C.Send_Count + Natural (Data'Length);
         Result := Accepted;
         Output (Item, Now, Id);
      end if;
   end Send;

   ---------------
   -- Send_Data --
   ---------------

   procedure Send_Data
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Seq    : Sequence_Number;
      Length : Natural;
      FIN    : Boolean)
   is
      C : Connection renames Item.Table (Id);
   begin
      Send_Segment
        (Item, Now, Id, Seq,
         (ACK => True, PSH => Length > 0, FIN => FIN, others => False),
         Natural (Seq - Data_Start (C)), Length, False);
   end Send_Data;

   --------------------
   -- Send_Reset_For --
   --------------------

   procedure Send_Reset_For
     (Item           : in out Connections;
      Now            : Time;
      Remote         : IPv4_Address;
      H              : Header;
      Payload_Length : Natural)
   is
      Reply   : Header :=
        (Source_Port      => H.Destination_Port,
         Destination_Port => H.Source_Port,
         others           => <>);
      Segment : Octets (1 .. Min_Header_Size) := (others => 0);
      Result  : Net.Links.Send_Result;
   begin
      if H.Control.ACK then
         Reply.Sequence := H.Acknowledgement;
         Reply.Control := (RST => True, others => False);
      else
         Reply.Acknowledgement :=
           H.Sequence + Segment_Length (H, Payload_Length);
         Reply.Control := RST_ACK;
      end if;

      Put (Segment, Item.Link.Source_For (Remote), Remote, Reply, No_Data);
      Item.Link.Send (Now, Remote, IPv4.Protocol_TCP, Segment, Result);
      Item.Stats.Sent := Item.Stats.Sent + 1;
      Item.Stats.Resets_Sent := Item.Stats.Resets_Sent + 1;
      if Result not in Net.Links.Sent | Net.Links.Held then
         Item.Stats.Not_Sent := Item.Stats.Not_Sent + 1;
      end if;
   end Send_Reset_For;

   ------------------
   -- Send_Segment --
   ------------------

   procedure Send_Segment
     (Item     : in out Connections;
      Now      : Time;
      Id       : Valid_Connection_Id;
      Seq      : Sequence_Number;
      Control  : Control_Bits;
      Offset   : Natural;
      Length   : Natural;
      With_MSS : Boolean)
   is
      C       : Connection renames Item.Table (Id);
      H       : Header :=
        (Source_Port      => C.Local_Port,
         Destination_Port => C.Remote_Port,
         Sequence         => Seq,
         Acknowledgement  => (if Control.ACK then C.RCV_NXT else 0),
         Control          => Control,
         Window           => 0,
         Urgent           => 0,
         MSS              => (if With_MSS then Max_Segment_Size else 0),
         Header_Length    => 0);
      Payload : Octets (1 .. Index (Length));
      Result  : Net.Links.Send_Result;
   begin
      if not Control.RST then
         H.Window := Interfaces.Unsigned_16 (Advertise (C));
      end if;

      for I in 0 .. Length - 1 loop
         Payload (Index (I) + 1) :=
           C.Send_Data ((C.Send_First + Offset + I) mod Buffer_Size);
      end loop;

      declare
         Segment : Octets (1 .. Index (Header_Size (H) + Length)) :=
                     (others => 0);
      begin
         Put (Segment, Item.Link.Source_For (C.Remote), C.Remote, H,
              Payload);
         Item.Link.Send (Now, C.Remote, IPv4.Protocol_TCP, Segment, Result);
      end;

      Item.Stats.Sent := Item.Stats.Sent + 1;
      if Control.RST then
         Item.Stats.Resets_Sent := Item.Stats.Resets_Sent + 1;
      end if;
      if Result not in Net.Links.Sent | Net.Links.Held then
         Item.Stats.Not_Sent := Item.Stats.Not_Sent + 1;
      end if;
      if Control.ACK then
         C.Ack_Pending := False;
      end if;
   end Send_Segment;

   ----------------
   -- Send_Space --
   ----------------

   function Send_Space
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (if Item.Table (Id).Failure /= None then 0
       else Buffer_Size - Item.Table (Id).Send_Count);

   ---------------
   -- Sent_Data --
   ---------------

   function Sent_Data (C : Connection) return Natural is
      Result : Natural := Flight (C);
   begin
      if not C.SYN_Acked and then Result > 0 then
         Result := Result - 1;
      end if;
      if C.FIN_Sent and then not C.FIN_Acked and then Result > 0 then
         Result := Result - 1;
      end if;
      return Result;
   end Sent_Data;

   --------------------------
   -- Slow_Start_Threshold --
   --------------------------

   function Slow_Start_Threshold
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (Item.Table (Id).SSTHRESH);

   ------------------
   -- Smoothed_RTT --
   ------------------

   function Smoothed_RTT
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural
   is (Item.Table (Id).SRTT);

   -----------
   -- Start --
   -----------

   procedure Start
     (Item   : in out Connections;
      Random : not null Random_Function)
   is
   begin
      Item.Random := Random;
      Item.Link.Set_Receiver (IPv4.Protocol_TCP, Item'Unchecked_Access);
   end Start;

   -----------
   -- State --
   -----------

   function State
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return State_Kind
   is (Item.Table (Id).State);

   --------------------
   -- Stop_Listening --
   --------------------

   procedure Stop_Listening
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Listener_Id)
   is
   begin
      for C in Item.Table'Range loop
         if Item.Table (C).In_Use and then Item.Table (C).Listener = Id then
            Fail (Item, Now, C, Reset, Send_Reset => True);
         end if;
      end loop;
      Item.Listeners (Id) := (others => <>);
   end Stop_Listening;

   ----------------------
   -- Syn_Sent_Arrives --
   ----------------------

   procedure Syn_Sent_Arrives
     (Item           : in out Connections;
      Now            : Time;
      Id             : Valid_Connection_Id;
      H              : Header;
      Payload_Length : Natural)
   is
      C : Connection renames Item.Table (Id);
   begin
      if H.Control.ACK
        and then (At_Or_Before (H.Acknowledgement, C.ISS)
                  or else Before (C.SND_MAX, H.Acknowledgement))
      then
         if not H.Control.RST then
            Send_Reset_For (Item, Now, C.Remote, H, Payload_Length);
         end if;
         return;
      end if;

      if H.Control.RST then
         if H.Control.ACK then
            Fail (Item, Now, Id, Refused, Send_Reset => False);
         end if;
         return;
      end if;

      if not H.Control.SYN then
         return;
      end if;

      C.IRS := H.Sequence;
      C.RCV_NXT := H.Sequence + 1;
      C.RCV_ADV := C.RCV_NXT;
      C.SND_MSS := Peer_MSS (H);
      C.SND_WND := Natural (H.Window);
      C.Max_SND_WND := C.SND_WND;
      C.SND_WL1 := H.Sequence;
      C.SND_WL2 := H.Acknowledgement;

      if H.Control.ACK then
         New_Ack (Item, Now, Id, H.Acknowledgement);
         Establish (Item, Id);
      else

         --  Both ends opened at once: the SYN is sent again with an
         --  acknowledgement (RFC 9293, section 3.5).

         C.State := Syn_Received;
         C.SND_NXT := C.SND_UNA;
         C.Timing := False;
      end if;

      C.Ack_Pending := True;
      Output (Item, Now, Id);
   end Syn_Sent_Arrives;

   -------------------
   -- Take_Accepted --
   -------------------

   procedure Take_Accepted
     (Item       : in out Connections;
      Listener   : Valid_Listener_Id;
      Connection : out Connection_Id)
   is
   begin
      Connection := No_Connection;
      for Id in Item.Table'Range loop
         declare
            C : Net.Connections.Connection renames Item.Table (Id);
         begin
            if C.In_Use and then C.Listener = Listener and then C.SYN_Acked
              and then (Connection = No_Connection
                        or else Before (C.Order,
                                        Item.Table (Connection).Order))
            then
               Connection := Id;
            end if;
         end;
      end loop;

      if Connection /= No_Connection then
         Item.Table (Connection).Listener := No_Listener;
         Item.Table (Connection).Owned := True;
      end if;
   end Take_Accepted;

   ------------------
   -- Take_Changed --
   ------------------

   procedure Take_Changed
     (Item    : in out Connections;
      Id      : Valid_Connection_Id;
      Changed : out Boolean)
   is
   begin
      Changed := Item.Table (Id).In_Use and then Item.Table (Id).Changed;
      Item.Table (Id).Changed := False;
   end Take_Changed;

   ---------------------------
   -- Take_Listener_Changed --
   ---------------------------

   procedure Take_Listener_Changed
     (Item    : in out Connections;
      Id      : Valid_Listener_Id;
      Changed : out Boolean)
   is
   begin
      Changed := Item.Listeners (Id).Open and then Item.Listeners (Id).Changed;
      Item.Listeners (Id).Changed := False;
   end Take_Listener_Changed;

   ----------
   -- Tick --
   ----------

   procedure Tick
     (Item : in out Connections;
      Now  : Time)
   is
   begin
      for Id in Item.Table'Range loop
         if Item.Table (Id).In_Use and then Item.Table (Id).Close_At <= Now
         then
            if Item.Table (Id).State /= Time_Wait then

               --  Close was called, and the far end hasn't let the
               --  connection close in time.

               Fail (Item, Now, Id, Timed_Out, Send_Reset => True);
            end if;
            Free (Item, Id);
         end if;

         if Item.Table (Id).In_Use
           and then Item.Table (Id).Retransmit_At <= Now
         then
            Timeout (Item, Now, Id);
         end if;

         if Item.Table (Id).In_Use
           and then Item.Table (Id).Persist_At <= Now
         then
            Probe (Item, Now, Id);
         end if;
      end loop;
   end Tick;

   -------------
   -- Timeout --
   -------------

   procedure Timeout
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
   is
      C : Connection renames Item.Table (Id);
   begin
      C.Retransmit_At := Time'Last;
      if Flight (C) = 0 then
         return;
      end if;

      C.Retries := C.Retries + 1;
      if C.Retries > (if C.SYN_Acked then Data_Retries else SYN_Retries)
      then
         Fail (Item, Now, Id, Timed_Out, Send_Reset => C.SYN_Acked);
         return;
      end if;

      if not C.SYN_Acked then
         C.SYN_Lost := True;
      elsif C.SND_WND > 0 then

         --  A loss, not a closed window (RFC 5681, section 3.1).

         C.SSTHRESH := Natural'Max (Flight (C) / 2, 2 * C.SND_MSS);
         C.CWND := C.SND_MSS;
      end if;

      C.In_Recovery := False;
      C.Recover := C.SND_MAX;
      C.Dup_Acks := 0;
      C.Timing := False;
      C.RTO := Natural'Min (C.RTO * 2, Max_RTO);

      --  Go back to the first byte not acknowledged, and send everything
      --  from there again (RFC 6298, section 5.4).

      C.SND_NXT := C.SND_UNA;
      if not C.FIN_Acked then
         C.FIN_Sent := False;
      end if;

      Item.Stats.Timeouts := Item.Stats.Timeouts + 1;
      Output (Item, Now, Id);
   end Timeout;

   -----------------
   -- Unreachable --
   -----------------

   overriding procedure Unreachable
     (Item        : in out Connections;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets)
   is
   begin
      if Payload'Length < 8 then
         return;
      end if;

      declare
         Ports : constant Header :=
           Ports_Of (Payload (Payload'First .. Payload'First + 7));
         Id    : constant Connection_Id :=
           Find (Item, Destination, Ports.Destination_Port,
                 Ports.Source_Port);
      begin
         if Id /= No_Connection and then Item.Table (Id).State = Syn_Sent
         then
            Fail (Item, Now, Id, Unreachable, Send_Reset => False);
         end if;
      end;
   end Unreachable;

   ----------------
   -- Update_RTT --
   ----------------

   procedure Update_RTT
     (C      : in out Connection;
      Sample : Natural)
   is
   begin
      if not C.Has_RTT then
         C.SRTT := Sample;
         C.RTTVAR := Sample / 2;
         C.Has_RTT := True;
      else
         declare
            Difference : constant Natural :=
              (if C.SRTT > Sample then C.SRTT - Sample
               else Sample - C.SRTT);
         begin
            C.RTTVAR := (3 * C.RTTVAR + Difference) / 4;
            C.SRTT := (7 * C.SRTT + Sample) / 8;
         end;
      end if;

      C.RTO := Natural'Min
        (Max_RTO,
         Natural'Max
           (Min_RTO,
            C.SRTT + Natural'Max (Clock_Granularity, 4 * C.RTTVAR)));
   end Update_RTT;

end Net.Connections;
