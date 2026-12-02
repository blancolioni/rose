with Interfaces;

package DNS.Resolvers is

   pragma Preelaborate;

   --  A resolver's queries and cache (ADR 0007, section 4, #300). It
   --  sends queries through a Transport, to the name servers it is given,
   --  and is given the answers that come back. Like net's protocol code,
   --  it is given the time, and does nothing by itself.

   Max_Queries : constant := 8;
   --  The names being looked up at once. Callers asking for a name that
   --  is being looked up share its query.

   Max_Cache : constant := 32;
   --  The answers kept, each until its time to live runs out. When the
   --  cache is full, the answer that would run out first goes.

   Max_TTL : constant := 86_400;
   --  An answer is kept for a day at most, whatever its time to live.

   Max_Servers : constant := 4;

   Retry_Time : constant := 2_000;
   --  A query with no answer is sent again after this many milliseconds,
   --  to the next name server.

   Rounds : constant := 3;
   --  A query is sent this many times to each name server before it
   --  fails.

   Server_Wait : constant := 10_000;
   --  A query that has had no name server to send to fails after this
   --  many milliseconds: the network may have no address yet.

   type Server_Count is range 0 .. Max_Servers;
   subtype Server_Index is Server_Count range 1 .. Server_Count'Last;
   type Server_List is array (Server_Index range <>) of IPv4_Address;

   type Transport is limited interface;

   procedure Send
     (Item   : in out Transport;
      Server : Server_Index;
      Data   : Octets)
   is abstract;
   --  Send Data to name server Server, on port 53. A query that is lost
   --  is sent again.

   type Random_Function is access function return Interfaces.Unsigned_16;

   type Query_Id is range 0 .. Max_Queries;
   No_Query : constant Query_Id := 0;

   type Outcome is (Waiting, Answered, Failed);

   type Failure_Kind is
     (No_Failure,
      No_Such_Name,    --  The name doesn't exist.
      No_Address,      --  The name has no address.
      No_Answer);      --  No name server answered.

   type Counter is mod 2 ** 32;

   type Resolver (Link : not null access Transport'Class) is
     tagged limited private;

   procedure Set_Servers
     (Item    : in out Resolver;
      Servers : Server_List);
   --  The name servers, in the order to ask them. Queries already sent
   --  send their next try to the new servers.

   function Servers (Item : Resolver) return Server_List;

   procedure Lookup
     (Item    : in out Resolver;
      Now     : Time;
      Name    : Name_Text;
      Random  : not null Random_Function;
      Query   : out Query_Id;
      Found   : out Boolean;
      Address : out IPv4_Address)
     with Pre => Name.Length > 0;
   --  Look Name up. Found is True, with its address, if the cache has
   --  it. If not, Query is the query for it, started now unless one has
   --  been already, and its outcome comes later: the caller waits until
   --  Has_Finished. Query is No_Query, and Found False, if Max_Queries
   --  are in flight. A new query's identifier comes from Random.

   function Find
     (Item : Resolver;
      Name : Name_Text)
      return Query_Id;
   --  The query for Name, or No_Query.

   function State
     (Item  : Resolver;
      Query : Query_Id)
      return Outcome
     with Pre => Query /= No_Query;

   function Address
     (Item  : Resolver;
      Query : Query_Id)
      return IPv4_Address
     with Pre => Query /= No_Query;
   --  The address, when State is Answered.

   function Failure
     (Item  : Resolver;
      Query : Query_Id)
      return Failure_Kind
     with Pre => Query /= No_Query;
   --  Why the query failed, when State is Failed.

   procedure Receive
     (Item   : in out Resolver;
      Now    : Time;
      Server : Server_Index;
      Data   : Octets);
   --  A datagram from name server Server: the answer to a query, or
   --  nothing that is waited for. An answer with an address is kept in
   --  the cache, unless its time to live is 0. A server that fails has
   --  the query sent at once to the next.

   procedure Tick
     (Item : in out Resolver;
      Now  : Time);
   --  Send again, or fail, the queries whose time has come.

   function Next_Deadline (Item : Resolver) return Time;
   --  When Tick next has something to do, or Time'Last.

   function Has_Finished (Item : Resolver) return Boolean;
   --  A query has been answered, or has failed, since Forget_Finished.

   procedure Forget_Finished (Item : in out Resolver);
   --  Free the queries that have finished, once their callers have been
   --  told.

   procedure Restored
     (Item : in out Resolver;
      Now  : Time);
   --  The system has been restored. The cache is emptied, since the
   --  resolver can't tell how long the system was down, and so which
   --  answers have run out (ADR 0007, section 6, wants them kept while
   --  they are valid, which needs the clock: #1337). Each query in
   --  flight is sent again, from the first name server, at its next Tick.

   procedure Empty_Cache (Item : in out Resolver);

   function Cache_Count (Item : Resolver) return Natural;

   function Sent (Item : Resolver) return Counter;
   --  The queries sent, counting each try.

private

   type Query_Record is
      record
         Used     : Boolean := False;
         Name     : Name_Text;
         Id       : Interfaces.Unsigned_16 := 0;
         State    : Outcome := Waiting;
         Address  : IPv4_Address := 0;
         Failure  : Failure_Kind := No_Failure;
         Tries    : Natural := 0;
         Started  : Time := 0;
         Deadline : Time := Time'Last;
      end record;

   type Query_Array is array (1 .. Query_Id'Last) of Query_Record;

   type Cache_Entry is
      record
         Used    : Boolean := False;
         Name    : Name_Text;
         Address : IPv4_Address := 0;
         Expires : Time := 0;
      end record;

   type Cache_Array is array (1 .. Max_Cache) of Cache_Entry;

   type Resolver (Link : not null access Transport'Class) is
     tagged limited
      record
         Servers      : Server_List (1 .. Server_Index'Last) :=
                          (others => 0);
         Server_Total : Server_Count := 0;
         Queries      : Query_Array;
         Cache        : Cache_Array;
         Finished     : Boolean := False;
         Sent_Count   : Counter := 0;
      end record;

end DNS.Resolvers;
