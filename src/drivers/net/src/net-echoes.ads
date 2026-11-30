with Interfaces;

package Net.Echoes is

   pragma Pure;

   --  The echo requests in flight (#297): which host each is for, its
   --  sequence number, when it was sent, and how it ended. The table
   --  sends nothing; its owner sends each request, and tells the table
   --  of replies, failures and the time.
   --
   --  A host's echoes end in the order they were started, as far as its
   --  callers can tell: Take_Oldest gives the oldest one's result only
   --  once it has ended, so a caller held for a later echo waits for
   --  the earlier ones (Network.Host.Echo).

   Max_Echoes : constant := 64;

   subtype Host_Id is Positive;
   --  The owner's name for the host that an echo is for.

   type Outcome is (Waiting, Replied, Failed, Timed_Out);

   type Table is private;

   procedure Start
     (Item     : in out Table;
      Host     : Host_Id;
      Now      : Time;
      Timeout  : Time;
      Sequence : out Interfaces.Unsigned_16;
      Started  : out Boolean);
   --  Record a new echo for Host, which times out at Now + Timeout, and
   --  give its sequence number. Started is False, and nothing is
   --  recorded, if the table is full.

   procedure Cancel
     (Item     : in out Table;
      Sequence : Interfaces.Unsigned_16);
   --  Forget the echo Sequence, whose request couldn't be sent.

   procedure Reply
     (Item     : in out Table;
      Sequence : Interfaces.Unsigned_16;
      Now      : Time;
      Host     : out Natural);
   --  The reply to the echo Sequence has come: it ends, Replied, with the
   --  time since it started. Host is its host, or 0 if no echo is
   --  waiting with that number.

   procedure Fail
     (Item     : in out Table;
      Sequence : Interfaces.Unsigned_16;
      Host     : out Natural);
   --  The echo Sequence can't be answered, as when its destination is
   --  unreachable: it ends, Failed. Host is as for Reply.

   procedure Fail_All (Item : in out Table);
   --  Every echo that is waiting ends, Failed, as at a restore.

   procedure Tick
     (Item : in out Table;
      Now  : Time);
   --  Every echo that is waiting and whose time is up ends, Timed_Out.

   function Next_Deadline (Item : Table) return Time;
   --  When the first echo that is waiting times out, or Time'Last.

   function Oldest_Has_Ended
     (Item : Table;
      Host : Host_Id)
      return Boolean;
   --  Whether Host's oldest echo has ended, so that Take_Oldest gives it.

   procedure Take_Oldest
     (Item       : in out Table;
      Host       : Host_Id;
      Result     : out Outcome;
      Round_Trip : out Time);
   --  If Host's oldest echo has ended, forget it, and give its outcome,
   --  and its round trip if it was Replied. Otherwise Result is Waiting,
   --  and nothing changes.

   function Count
     (Item : Table;
      Host : Host_Id)
      return Natural;
   --  How many echoes Host has in the table.

private

   type Entry_Record is
      record
         Used       : Boolean := False;
         Host       : Host_Id := 1;
         Order      : Interfaces.Unsigned_64 := 0;
         Sequence   : Interfaces.Unsigned_16 := 0;
         Sent       : Time := 0;
         Deadline   : Time := 0;
         State      : Outcome := Waiting;
         Round_Trip : Time := 0;
      end record;

   type Entry_Array is array (1 .. Max_Echoes) of Entry_Record;

   type Table is
      record
         Entries       : Entry_Array;
         Next_Sequence : Interfaces.Unsigned_16 := 1;
         Next_Order    : Interfaces.Unsigned_64 := 1;
      end record;

end Net.Echoes;
