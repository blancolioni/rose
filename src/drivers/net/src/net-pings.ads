with Interfaces;

with Net.Echoes;
with Net.Links;

package Net.Pings is

   pragma Preelaborate;

   --  ICMP on a link (#297). A Pinger is the link's receiver for
   --  protocol 1:
   --
   --  - it answers echo requests for the link's address;
   --  - it sends echo requests for its owner, and keeps them in a
   --    Net.Echoes table until their replies come, or they fail or time
   --    out;
   --  - a destination unreachable for one of its echoes fails it, and
   --    one for another protocol's packet goes to that protocol, through
   --    the link's Report_Unreachable.
   --
   --  Like the link, it is given the time, and does nothing by itself.

   Echo_Data_Size : constant := 32;
   --  The bytes of data that an echo request carries.

   type Pinger (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with private;

   overriding procedure Receive
     (Item        : in out Pinger;
      Now         : Time;
      Source      : IPv4_Address;
      Destination : IPv4_Address;
      Payload     : Octets);

   overriding procedure Unreachable
     (Item        : in out Pinger;
      Now         : Time;
      Destination : IPv4_Address;
      Payload     : Octets);
   --  The link gave up on the next hop of one of its echo requests.

   procedure Start
     (Item       : in out Pinger;
      Identifier : Interfaces.Unsigned_16);
   --  Become the link's receiver for ICMP, and send echo requests with
   --  Identifier, which should be hard to guess (#1260).

   procedure Echo
     (Item        : in out Pinger;
      Now         : Time;
      Host        : Net.Echoes.Host_Id;
      Destination : IPv4_Address;
      Timeout     : Time;
      Started     : out Boolean);
   --  Send an echo request to Destination for Host, which times out after
   --  Timeout. Started is False, and nothing is recorded, if the table is
   --  full, or the link can't send it: no address, no route, or busy.
   --  A request held while ARP asks for the next hop has started.

   procedure Tick
     (Item : in out Pinger;
      Now  : Time);
   --  Time out the echoes whose time is up.

   function Next_Deadline (Item : Pinger) return Time;

   procedure Fail_All (Item : in out Pinger);
   --  Every echo that is waiting fails, as at a restore.

   function Oldest_Has_Ended
     (Item : Pinger;
      Host : Net.Echoes.Host_Id)
      return Boolean;

   procedure Take_Oldest
     (Item       : in out Pinger;
      Host       : Net.Echoes.Host_Id;
      Result     : out Net.Echoes.Outcome;
      Round_Trip : out Time);
   --  As Net.Echoes.Take_Oldest.

   function Has_Ended (Item : Pinger) return Boolean;
   --  Whether an echo has ended since Clear_Ended: its owner then looks
   --  for the hosts whose oldest echo has ended.

   procedure Clear_Ended (Item : in out Pinger);

   type Counter is mod 2 ** 32;

   type Statistics is
      record
         Requests_Answered : Counter := 0;
         Replies           : Counter := 0;
         Unmatched         : Counter := 0;
         --  Replies with another identifier, or for no echo in flight.
         Unreachable       : Counter := 0;
         Malformed         : Counter := 0;
      end record;

   function Counts (Item : Pinger) return Statistics;

private

   type Pinger (Link : not null access Net.Links.Link'Class) is
     limited new Net.Links.Receiver with
      record
         Identifier : Interfaces.Unsigned_16 := 0;
         Echoes     : Net.Echoes.Table;
         Ended      : Boolean := False;
         Stats      : Statistics;
      end record;

end Net.Pings;
