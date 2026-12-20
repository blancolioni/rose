with Interfaces;

with Net.Links;
with Net.TCP;

package Net.Connections is

   pragma Preelaborate;

   --  TCP on a link (#301, ADR 0007). A Connections is the link's
   --  receiver for protocol 6, and keeps the connections and listeners
   --  that its owner opens. It follows RFC 9293 for the connection
   --  states, RFC 6298 for the retransmission timeout and RFC 5681 for
   --  congestion control: slow start, congestion avoidance, and fast
   --  retransmit and recovery.
   --
   --  Each connection has a send buffer and a receive buffer of
   --  Buffer_Size bytes. Segments that arrive out of order are dropped,
   --  and acknowledged with the sequence number that was expected, so
   --  the sender's fast retransmit sends the missing one again. Since
   --  everything after a hole is dropped, a partial acknowledgement in
   --  fast recovery (RFC 6582) sends again from the hole. There
   --  are no delayed acknowledgements, no Nagle algorithm, and no window
   --  scaling, selective acknowledgements or timestamps.
   --
   --  A connection is owned while a client holds it: from Open, or from
   --  Take_Accepted. Close gives it up. It then closes by itself, and
   --  its slot is freed once it is closed, or Orphan_Timeout after Close
   --  at the latest.
   --
   --  Like the link, it is given the time, and does nothing by itself:
   --  its owner calls Tick at Next_Deadline.

   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_32;

   Max_Connections : constant := 16;
   Max_Listeners   : constant := 8;
   Backlog         : constant := 4;
   --  The connections that a listener holds before they are accepted,
   --  counting those still in their handshake.

   Buffer_Size : constant := 8_192;
   --  Each connection's send buffer, and its receive buffer.

   Max_Segment_Size : constant :=
     Net.Links.Max_Payload_Size - Net.TCP.Min_Header_Size;
   --  1460 bytes: packets aren't fragmented.

   Min_Segment_Size : constant := 64;
   --  A peer's size option below this is taken as this.

   Max_Segment_Lifetime : constant := 30_000;
   --  In milliseconds. Time_Wait lasts twice this.

   Initial_RTO       : constant := 1_000;
   Min_RTO           : constant := 1_000;
   Max_RTO           : constant := 60_000;
   Clock_Granularity : constant := 10;
   --  In milliseconds (RFC 6298).

   SYN_Retries  : constant := 3;
   --  A SYN is sent at 0, 1, 3 and 7 seconds, and the connection fails
   --  at 15 seconds.
   Data_Retries : constant := 8;
   --  Timeouts in a row, with nothing acknowledged, before a connection
   --  fails.

   Orphan_Timeout : constant := 60_000;
   --  How long a connection may take to close after Close.

   First_Ephemeral : constant := 49_152;
   Last_Ephemeral  : constant := 65_535;
   --  The local ports that connections are given (RFC 6335).

   subtype Port_Number is Net.TCP.Port_Number;

   type Connection_Id is range 0 .. Max_Connections;
   No_Connection : constant Connection_Id := 0;
   subtype Valid_Connection_Id is
     Connection_Id range 1 .. Max_Connections;

   type Listener_Id is range 0 .. Max_Listeners;
   No_Listener : constant Listener_Id := 0;
   subtype Valid_Listener_Id is Listener_Id range 1 .. Max_Listeners;

   type Random_Function is access function return Interfaces.Unsigned_32;

   type State_Kind is
     (Closed, Syn_Sent, Syn_Received, Established, Fin_Wait_1, Fin_Wait_2,
      Close_Wait, Closing, Last_Ack, Time_Wait);
   --  RFC 9293, section 3.3.2. Listening is a listener's, not a
   --  connection's.

   type Failure_Kind is
     (None,
      Refused,      --  The far end reset the connection while opening.
      Unreachable,  --  The far end can't be reached.
      Timed_Out,    --  Nothing was acknowledged after the retries.
      Reset);       --  Reset by the far end, or by Abort_All.

   type Connections (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with private;

   overriding procedure Receive
     (Item        : in out Connections;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets);

   overriding procedure Unreachable
     (Item        : in out Connections;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets);
   --  The link gave up on the next hop of a segment, or an ICMP
   --  destination unreachable quotes one: a connection that is opening
   --  fails. One that is open keeps trying, until it times out.

   procedure Start
     (Item   : in out Connections;
      Random : not null Random_Function);
   --  Become the link's receiver for TCP. Initial sequence numbers and
   --  the start of the search for a free port come from Random, which
   --  should be hard to guess (ADR 0007, section 9).

   --  Connections.

   procedure Open
     (Item        : in out Connections;
      Now         : Time;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Id          : out Connection_Id)
     with Pre => Remote_Port /= 0;
   --  Open a connection to Remote and Remote_Port, from an ephemeral
   --  port, and send its SYN. Id is No_Connection if every slot is in
   --  use; a slot in Time_Wait is taken if none is free.

   function Is_Owned
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Boolean;

   function State
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return State_Kind;

   function Failure
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Failure_Kind;
   --  Why the connection closed, or None. A connection that has failed
   --  is Closed.

   function Local_Port
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Port_Number;

   function Remote
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return IPv4_Address;

   function Remote_Port
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Port_Number;

   type Receive_Result is
     (Data,           --  Some data, up to Last.
      Empty,          --  Nothing yet.
      End_Of_Stream,  --  The far end has closed its side, and every
                      --  byte it sent has been taken.
      Failed);        --  The connection has failed.

   procedure Receive
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Buffer : out Octets;
      Last   : out Index;
      Result : out Receive_Result)
     with Pre => Is_Owned (Item, Id);
   --  Take received bytes into Buffer, up to Last, which is
   --  Buffer'First - 1 unless the result is Data. Taking them opens the
   --  window, which is sent to the far end if it has grown enough.

   type Send_Result is
     (Accepted,  --  All of Data is in the send buffer.
      Full,      --  Data doesn't fit in the space left: nothing is taken.
      Too_Long,  --  Data is longer than Buffer_Size, so it never fits.
      Failed);   --  The connection has failed.

   procedure Send
     (Item   : in out Connections;
      Now    : Time;
      Id     : Valid_Connection_Id;
      Data   : Octets;
      Result : out Send_Result)
     with Pre => Is_Owned (Item, Id);
   --  Put all of Data in the send buffer, or none of it, and send what
   --  the windows allow. Data can be given while the connection is still
   --  opening.

   function Send_Space
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;
   --  How many bytes Send would take now.

   procedure Close
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Connection_Id)
     with Pre => Is_Owned (Item, Id);
   --  Give the connection up. It sends what is in its send buffer and
   --  then a FIN, unless received data is still waiting to be taken, or
   --  it is still opening: then it is reset at once.

   --  Listeners.

   procedure Listen
     (Item : in out Connections;
      Port : Port_Number;
      Id   : out Listener_Id)
     with Pre => Port /= 0;
   --  Accept connections to Port. Id is No_Listener if something is
   --  listening on Port already, or there are Max_Listeners.

   procedure Listen_At
     (Item : in out Connections;
      Id   : Valid_Listener_Id;
      Port : Port_Number)
     with Pre => not Is_Listening (Item, Id) and then Port /= 0;
   --  Listen on Port with the listener Id: a new version of net takes
   --  over the listeners that the old one had, with their indices
   --  (#1262). Nothing is waiting to be accepted.

   procedure Stop_Listening
     (Item : in out Connections;
      Now  : Time;
      Id   : Valid_Listener_Id);
   --  Stop listening, and reset the connections that haven't been
   --  accepted.

   function Is_Listening
     (Item : Connections;
      Id   : Valid_Listener_Id)
      return Boolean;

   function Has_Waiting
     (Item : Connections;
      Id   : Valid_Listener_Id)
      return Boolean
     with Pre => Is_Listening (Item, Id);
   --  Whether Take_Accepted would give a connection.

   procedure Take_Accepted
     (Item       : in out Connections;
      Listener   : Valid_Listener_Id;
      Connection : out Connection_Id)
     with Pre => Is_Listening (Item, Listener);
   --  The oldest connection to Listener's port that has finished its
   --  handshake, which is now owned, or No_Connection.

   --  What has changed, so that the owner can answer held calls.

   function Has_Changed (Item : Connections) return Boolean;
   --  Whether a connection or a listener has changed since
   --  Clear_Changed: its owner then asks each of them.

   procedure Clear_Changed (Item : in out Connections);

   procedure Take_Changed
     (Item    : in out Connections;
      Id      : Valid_Connection_Id;
      Changed : out Boolean);
   --  Whether the connection has changed since this was last asked:
   --  data or a FIN has arrived, space has opened in its send buffer, it
   --  has been opened, or it has failed.

   procedure Take_Listener_Changed
     (Item    : in out Connections;
      Id      : Valid_Listener_Id;
      Changed : out Boolean);
   --  Whether a connection has become waiting for the listener since
   --  this was last asked.

   --  Time.

   function Next_Deadline (Item : Connections) return Time;
   --  When Tick next has something to do, or Time'Last if never.

   procedure Tick
     (Item : in out Connections;
      Now  : Time);
   --  Retransmit, probe a zero window, and end Time_Wait and connections
   --  that have taken too long to close.

   procedure Abort_All (Item : in out Connections);

   procedure Add_Aborted
     (Item        : in out Connections;
      Id          : Valid_Connection_Id;
      Remote      : IPv4_Address;
      Remote_Port : Port_Number;
      Local_Port  : Port_Number);
   --  An owned connection Id between Local_Port and Remote's
   --  Remote_Port, failed with Reset, as Abort_All leaves one: a new
   --  version of net takes over the connections that the old one had
   --  given out, which a handover resets, as a restore does (ADR 0007,
   --  section 8; #1262). It has changed, so that its held calls fail.
   --  Reset every connection, without telling the far end, and keep the
   --  listeners with no connections waiting, as at a restore (ADR 0007,
   --  section 6). Owned connections fail with Reset; the others are
   --  freed.

   --  For tests and statistics.

   function Congestion_Window
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;

   function Slow_Start_Threshold
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;

   function Smoothed_RTT
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;
   --  In milliseconds, or 0 before the first sample.

   function Retransmission_Timeout
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;

   function Peer_Segment_Size
     (Item : Connections;
      Id   : Valid_Connection_Id)
      return Natural;
   --  The largest segment that is sent to the far end.

   type Counter is mod 2 ** 32;

   type Statistics is
      record
         Received         : Counter := 0;
         Sent             : Counter := 0;
         Malformed        : Counter := 0;
         Unmatched        : Counter := 0;
         --  Segments for no connection or listener.
         Resets_Sent      : Counter := 0;
         Timeouts         : Counter := 0;
         --  Retransmissions after the timer expired.
         Fast_Retransmits : Counter := 0;
         Out_Of_Order     : Counter := 0;
         --  Segments dropped because they didn't start at the next
         --  sequence number expected.
         Refused_SYNs     : Counter := 0;
         --  SYNs dropped because the backlog or the table was full.
         Window_Probes    : Counter := 0;
         Not_Sent         : Counter := 0;
         --  Segments that the link could neither send nor hold.
      end record;

   function Counts (Item : Connections) return Statistics;

private

   subtype Sequence_Number is Net.TCP.Sequence_Number;

   subtype Ring_Index is Natural range 0 .. Buffer_Size - 1;
   type Ring is array (Ring_Index) of Octet;

   type Connection is
      record
         In_Use       : Boolean := False;
         State        : State_Kind := Closed;
         Owned        : Boolean := False;
         Listener     : Listener_Id := No_Listener;
         --  A passive connection that hasn't been accepted yet.
         Order        : Interfaces.Unsigned_32 := 0;
         Failure      : Failure_Kind := None;
         Changed      : Boolean := False;

         Remote       : IPv4_Address := Any_Address;
         Remote_Port  : Port_Number := 0;
         Local_Port   : Port_Number := 0;

         --  Sending (RFC 9293, section 3.3.1). The send buffer holds the
         --  data from SND.UNA on, that hasn't been acknowledged:
         --  Send_Count bytes, from Send_First.

         ISS          : Sequence_Number := 0;
         SND_UNA      : Sequence_Number := 0;
         SND_NXT      : Sequence_Number := 0;
         SND_MAX      : Sequence_Number := 0;
         --  The highest SND.NXT has been: after a timeout, SND.NXT goes
         --  back to SND.UNA, and segments are sent again from there.
         SND_WND      : Natural := 0;
         Max_SND_WND  : Natural := 0;
         SND_WL1      : Sequence_Number := 0;
         SND_WL2      : Sequence_Number := 0;
         SND_MSS      : Natural := Net.TCP.Default_MSS;
         SYN_Acked    : Boolean := False;
         FIN_Queued   : Boolean := False;
         --  Close was called: a FIN follows the data.
         FIN_Sent     : Boolean := False;
         --  SND.NXT is past the FIN.
         FIN_Acked    : Boolean := False;
         Send_Data    : Ring := (others => 0);
         Send_First   : Ring_Index := 0;
         Send_Count   : Natural := 0;

         --  Receiving. The receive buffer holds the data that hasn't
         --  been taken: Recv_Count bytes, from Recv_First.

         IRS          : Sequence_Number := 0;
         RCV_NXT      : Sequence_Number := 0;
         RCV_ADV      : Sequence_Number := 0;
         --  The right edge of the window last sent: RCV.NXT + RCV.WND.
         FIN_Received : Boolean := False;
         Ack_Pending  : Boolean := False;
         Recv_Data    : Ring := (others => 0);
         Recv_First   : Ring_Index := 0;
         Recv_Count   : Natural := 0;

         --  The retransmission timeout (RFC 6298), in milliseconds.

         Has_RTT      : Boolean := False;
         SRTT         : Natural := 0;
         RTTVAR       : Natural := 0;
         RTO          : Natural := Initial_RTO;
         Timing       : Boolean := False;
         Timed_Seq    : Sequence_Number := 0;
         Timed_At     : Time := 0;
         Retries      : Natural := 0;

         --  Congestion control (RFC 5681), in bytes.

         CWND         : Natural := 0;
         SSTHRESH     : Natural := 65_535;
         Dup_Acks     : Natural := 0;
         In_Recovery  : Boolean := False;
         Recover      : Sequence_Number := 0;
         --  SND.MAX when fast recovery or the last timeout began: an
         --  acknowledgement of less than this is partial, and a third
         --  duplicate doesn't start fast retransmit (RFC 6582).
         Rewound      : Boolean := False;
         --  A partial acknowledgement in this recovery has sent again
         --  from SND.UNA.
         SYN_Lost     : Boolean := False;

         --  Timers, Time'Last when not set.

         Retransmit_At : Time := Time'Last;
         Persist_At    : Time := Time'Last;
         Persist_Shift : Natural := 0;
         Close_At      : Time := Time'Last;
         --  The end of Time_Wait, or of Orphan_Timeout after Close.
      end record;

   type Connection_Array is array (Valid_Connection_Id) of Connection;

   type Listener is
      record
         Open    : Boolean := False;
         Port    : Port_Number := 0;
         Changed : Boolean := False;
      end record;

   type Listener_Array is array (Valid_Listener_Id) of Listener;

   type Connections (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with
      record
         Table      : Connection_Array;
         Listeners  : Listener_Array;
         Random     : Random_Function := null;
         Next_Order : Interfaces.Unsigned_32 := 0;
         Changed    : Boolean := False;
         Stats      : Statistics;
      end record;

end Net.Connections;
