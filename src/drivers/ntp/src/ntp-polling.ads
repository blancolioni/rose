with Ada.Streams;
with Interfaces;

with NTP.Packets;

package NTP.Polling is

   pragma Pure;

   --  When ntp asks, whom it asks, and what it does with the answers
   --  (ADR 0072, sections 5 to 7). A round asks up to Round_Size servers
   --  at once, takes their replies for Reply_Window, and then chooses an
   --  offset among them with NTP.Selection.
   --
   --  Until the clock is set, a round follows the last after
   --  First_Interval, and each wait doubles, up to Max_Unset_Interval.
   --  Once a round agrees and the clock is or will be set, the next is
   --  after Set_Interval, and while the clock is set no server is asked
   --  twice within its own interval, Server_Interval to begin with, which
   --  a Kiss-o'-Death RATE doubles. DENY and RSTR drop a server until the
   --  next restore.
   --
   --  A round after one that agreed starts from the first server, the
   --  one most preferred. A round after one that didn't starts after the
   --  last server that it asked, and goes round the list, so that every
   --  server is asked in time, however many of the first are dead.
   --
   --  Times are on the monotonic clock, which never goes back, even
   --  across a restore (ADR 0020).

   type Moment is new Interfaces.Unsigned_64;
   --  Nanoseconds since the system was first started, as
   --  Time.Clock.Monotonic gives them.

   Max_Servers : constant := 8;
   --  The servers that ntp keeps: the network's first, and the defaults.

   Round_Size : constant := 4;
   --  Up to four servers a round (ADR 0072, section 5).

   First_Interval      : constant Nanoseconds := 2 * Second;
   Max_Unset_Interval  : constant Nanoseconds := 64 * Second;
   Set_Interval        : constant Nanoseconds := 1_024 * Second;
   Server_Interval     : constant Nanoseconds := 64 * Second;
   Max_Server_Interval : constant Nanoseconds := 65_536 * Second;
   Reply_Window        : constant Nanoseconds := 2 * Second;

   Step_Threshold : constant Nanoseconds := 500 * Millisecond;
   --  A trusted clock is corrected only when it is further off than this
   --  (ADR 0072, section 1).

   Max_Name_Length : constant := 253;

   subtype Name_Length is Natural range 0 .. Max_Name_Length;

   type Server_Name is
      record
         Length : Name_Length := 0;
         Text   : String (1 .. Max_Name_Length) := (others => ' ');
      end record;
   --  A server's name or address, as the network or the defaults give
   --  it.

   function To_Name (Text : String) return Server_Name
     with Pre => Text'Length <= Max_Name_Length;

   function Image (Name : Server_Name) return String
   is (Name.Text (1 .. Name.Length));

   type Name_Array is array (Positive range <>) of Server_Name;

   subtype Server_Count is Natural range 0 .. Max_Servers;
   subtype Server_Index is Positive range 1 .. Max_Servers;

   subtype Slot_Count is Natural range 0 .. Round_Size;
   subtype Slot_Index is Positive range 1 .. Round_Size;

   type Slot_Servers is array (Slot_Index) of Server_Index;
   --  The server that each slot of a round asks.

   type Poller is private;
   --  The schedule, the servers and the round in progress. It holds no
   --  caps, so that a new version of ntp takes it over as it is.

   procedure Start (Item : out Poller; Now : Moment);
   --  A poller with no servers, whose first round is due at Now.

   procedure Set_Servers (Item : in out Poller; Names : Name_Array);
   --  The servers to ask, in order of preference: the first Max_Servers
   --  distinct names of Names, leaving out empty ones. A server that was
   --  in the list before keeps its interval, and stays dropped if it
   --  was. Must not be called during a round.

   function Count (Item : Poller) return Server_Count;

   function Server (Item : Poller; Index : Server_Index) return Server_Name
     with Pre => Index <= Count (Item);

   function In_Round (Item : Poller) return Boolean;

   function Next_Event (Item : Poller) return Moment;
   --  When the round ends, during one, and otherwise when the next is
   --  due.

   procedure Start_Round
     (Item    : in out Poller;
      Now     : Moment;
      Trusted : Boolean;
      Servers : out Slot_Servers;
      Slots   : out Slot_Count)
     with Pre  => not In_Round (Item),
          Post => In_Round (Item) = (Slots > 0);
   --  Choose the servers of a round: up to Round_Size of those that
   --  aren't dropped, and, when the clock is Trusted, that weren't asked
   --  within their interval, from where this round starts. Servers
   --  (1 .. Slots) are their indices. If there are none, the next round
   --  is scheduled as after one that didn't agree.

   procedure Abandon (Item : in out Poller; Slot : Slot_Index)
     with Pre => In_Round (Item) and then Slot <= Slots (Item);
   --  Slot's server can't be asked this round: its name has no address,
   --  it has the same address as another slot's, or it can't be reached.
   --  Its replies are not taken.

   procedure Take_Reply
     (Item  : in out Poller;
      Slot  : Slot_Index;
      Reply : NTP.Packets.Reply)
     with Pre => In_Round (Item) and then Slot <= Slots (Item);
   --  A reply to Slot's request. A usable one is the slot's answer, if
   --  it has none; RATE doubles the server's interval; DENY and RSTR
   --  drop it. Other replies are ignored, and the slot keeps waiting.

   function Slots (Item : Poller) return Slot_Count;
   --  The slots of the round in progress, or 0.

   function All_Answered (Item : Poller) return Boolean
     with Pre => In_Round (Item);
   --  Every slot of the round has an answer or is abandoned: the round
   --  can finish before its window ends.

   procedure Finish_Round
     (Item    : in out Poller;
      Now     : Moment;
      Trusted : Boolean;
      Correct : out Boolean;
      Offset  : out Nanoseconds)
     with Pre  => In_Round (Item),
          Post => not In_Round (Item);
   --  End the round, and choose among its answers. Correct is True if the
   --  servers agree, the clock isn't Trusted or is more than
   --  Step_Threshold off, and the offset isn't one that the clock refused
   --  that no round has disagreed with since. Offset is then what to
   --  add to the clock.

   procedure Refused
     (Item   : in out Poller;
      Now    : Moment;
      Offset : Nanoseconds);
   --  The clock refused Offset (ADR 0072, section 4). It isn't tried again
   --  until a round agrees on a different one, and the next round is
   --  scheduled as after one that didn't agree.

   procedure Restored (Item : in out Poller; Now : Moment);
   --  The system was restored: the clock may be held at the checkpoint's
   --  time. Any round in progress is abandoned, dropped servers are asked
   --  again, each server's interval is Server_Interval again, the waits
   --  start again, and a round, from the first server, is due at once.

   procedure Retry (Item : in out Poller; Now : Moment)
     with Post => not In_Round (Item);
   --  A call that ntp made for the round failed, and not because of the
   --  servers: the clock, net or the timer couldn't be reached, as while
   --  one of them is replaced, or the clock failed to make a correction
   --  without refusing it. Any round in progress ends without an answer,
   --  and the next is scheduled as after one that didn't agree. An offset
   --  that the clock refused before is still not tried.

   procedure Read_Without_Start
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Poller);
   --  Read a poller as Poller'Write wrote it before rounds went round the
   --  list (#2342), in formats 1 and 2 of ntp's state. Its next round
   --  starts from the first server.

private

   type Server_Record is
      record
         Name         : Server_Name;
         Interval     : Nanoseconds := Server_Interval;
         Next_Allowed : Moment := 0;
         Dropped      : Boolean := False;
      end record;

   type Server_Array is array (Server_Index) of Server_Record;

   type Slot_Record is
      record
         Server    : Server_Index := 1;
         Abandoned : Boolean := False;
         Answered  : Boolean := False;
         Offset    : Nanoseconds := 0;
         Delay_Of  : Nanoseconds := 0;
      end record;

   type Slot_Array is array (Slot_Index) of Slot_Record;

   type Poller is
      record
         Servers      : Server_Array;
         Server_Count : Polling.Server_Count := 0;
         Wait         : Nanoseconds := First_Interval;
         Next_Round   : Moment := 0;
         Round_Ends   : Moment := 0;
         Slots        : Slot_Array;
         Slot_Count   : Polling.Slot_Count := 0;
         Have_Refused : Boolean := False;
         Refused      : Nanoseconds := 0;
         Next_Start   : Server_Index := 1;
      end record;
   --  Wait is the wait before the next round after one that doesn't
   --  agree. Slot_Count is 0 between rounds. Next_Start is the server
   --  that the next round looks at first; if the list has shrunk past
   --  it, the first.

   type Poller_Without_Start is
      record
         Servers      : Server_Array;
         Server_Count : Polling.Server_Count := 0;
         Wait         : Nanoseconds := First_Interval;
         Next_Round   : Moment := 0;
         Round_Ends   : Moment := 0;
         Slots        : Slot_Array;
         Slot_Count   : Polling.Slot_Count := 0;
         Have_Refused : Boolean := False;
         Refused      : Nanoseconds := 0;
      end record;
   --  A poller as formats 1 and 2 of ntp's state hold it. Its components
   --  are Poller's first, in the same order, so that 'Read reads what
   --  Poller'Write wrote.

   function Count (Item : Poller) return Server_Count
   is (Item.Server_Count);

   function Server (Item : Poller; Index : Server_Index) return Server_Name
   is (Item.Servers (Index).Name);

   function In_Round (Item : Poller) return Boolean
   is (Item.Slot_Count > 0);

   function Slots (Item : Poller) return Slot_Count
   is (Item.Slot_Count);

end NTP.Polling;
