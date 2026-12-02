with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;                 use Interfaces;

with Net;
with DNS;                        use DNS;
with DNS.Messages;
with DNS.Resolvers;

procedure Test_DNS is

   --  The tests of the resolver's protocol code (#300), run on the host.
   --  Each check is reported, and the exit status is 1 if any failed.

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type DNS.Messages.Answer_Kind;
   use type DNS.Resolvers.Failure_Kind;
   use type DNS.Resolvers.Outcome;
   use type DNS.Resolvers.Query_Id;
   use type DNS.Resolvers.Server_Count;
   use type Net.IPv4_Address;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   --  An answer, built a record at a time.

   type Builder is
      record
         Data : Octets (1 .. 600) := (others => 0);
         Last : Index := 0;
      end record;

   --  A transport that keeps what it was given to send.

   type Recorder is limited new DNS.Resolvers.Transport with
      record
         Sent      : Natural := 0;
         Server    : DNS.Resolvers.Server_Count := 0;
         Last      : Octets (1 .. 600) := (others => 0);
         Last_Size : Index := 0;
      end record;

   overriding procedure Send
     (Item   : in out Recorder;
      Server : DNS.Resolvers.Server_Index;
      Data   : Octets);

   Next_Random : Unsigned_16 := 16#4000#;

   procedure Add (Item : in out Builder; Data : Octets);

   procedure Add_16 (Item : in out Builder; Value : Unsigned_16);

   procedure Add_32 (Item : in out Builder; Value : Unsigned_32);

   procedure Add_Name (Item : in out Builder; Text : String);
   --  Text as labels, ending with the root's empty label.

   procedure Add_Record
     (Item  : in out Builder;
      Owner : Octets;
      Kind  : Unsigned_16;
      TTL   : Unsigned_32;
      Data  : Octets);
   --  A resource record whose owner's name is Owner, on the wire.

   function Answer_Header
     (Id      : Unsigned_16;
      Name    : String;
      Flags   : Unsigned_16 := 16#8180#;
      Answers : Unsigned_16 := 0)
      return Builder;
   --  The header and question of an answer for Name.

   procedure Check (Name : String; Ok : Boolean);

   function Contents (Item : Builder) return Octets;

   function Name_Of (Text : String) return Name_Text;
   --  Text, normalized.

   Question_Pointer : constant Octets := (16#C0#, 16#0C#);
   --  A pointer to the question's name, at offset 12.

   function Random return Unsigned_16;

   procedure Test_Messages;
   procedure Test_Names;
   procedure Test_Resolver;

   function Wire (Text : String) return Octets;
   --  Text as labels on the wire.

   ---------
   -- Add --
   ---------

   procedure Add (Item : in out Builder; Data : Octets) is
   begin
      Item.Data (Item.Last + 1 .. Item.Last + Data'Length) := Data;
      Item.Last := Item.Last + Data'Length;
   end Add;

   ------------
   -- Add_16 --
   ------------

   procedure Add_16 (Item : in out Builder; Value : Unsigned_16) is
   begin
      Add (Item, (Octet (Shift_Right (Value, 8)), Octet (Value and 255)));
   end Add_16;

   ------------
   -- Add_32 --
   ------------

   procedure Add_32 (Item : in out Builder; Value : Unsigned_32) is
   begin
      Add_16 (Item, Unsigned_16 (Shift_Right (Value, 16)));
      Add_16 (Item, Unsigned_16 (Value and 16#FFFF#));
   end Add_32;

   --------------
   -- Add_Name --
   --------------

   procedure Add_Name (Item : in out Builder; Text : String) is
   begin
      Add (Item, Wire (Text));
   end Add_Name;

   ----------------
   -- Add_Record --
   ----------------

   procedure Add_Record
     (Item  : in out Builder;
      Owner : Octets;
      Kind  : Unsigned_16;
      TTL   : Unsigned_32;
      Data  : Octets)
   is
   begin
      Add (Item, Owner);
      Add_16 (Item, Kind);
      Add_16 (Item, 1);
      Add_32 (Item, TTL);
      Add_16 (Item, Unsigned_16 (Data'Length));
      Add (Item, Data);
   end Add_Record;

   -------------------
   -- Answer_Header --
   -------------------

   function Answer_Header
     (Id      : Unsigned_16;
      Name    : String;
      Flags   : Unsigned_16 := 16#8180#;
      Answers : Unsigned_16 := 0)
      return Builder
   is
      Result : Builder;
   begin
      Add_16 (Result, Id);
      Add_16 (Result, Flags);
      Add_16 (Result, 1);
      Add_16 (Result, Answers);
      Add_16 (Result, 0);
      Add_16 (Result, 0);
      Add_Name (Result, Name);
      Add_16 (Result, 1);
      Add_16 (Result, 1);
      return Result;
   end Answer_Header;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   --------------
   -- Contents --
   --------------

   function Contents (Item : Builder) return Octets is
   begin
      return Item.Data (1 .. Item.Last);
   end Contents;

   -------------
   -- Name_Of --
   -------------

   function Name_Of (Text : String) return Name_Text is
      Result : Name_Text;
      Valid  : Boolean;
   begin
      Normalize (Text, Result, Valid);
      if not Valid then
         raise Program_Error with "not a name: " & Text;
      end if;
      return Result;
   end Name_Of;

   ------------
   -- Random --
   ------------

   function Random return Unsigned_16 is
   begin
      Next_Random := Next_Random + 1;
      return Next_Random;
   end Random;

   ----------
   -- Send --
   ----------

   overriding procedure Send
     (Item   : in out Recorder;
      Server : DNS.Resolvers.Server_Index;
      Data   : Octets)
   is
   begin
      Item.Sent := Item.Sent + 1;
      Item.Server := Server;
      Item.Last (1 .. Data'Length) := Data;
      Item.Last_Size := Data'Length;
   end Send;

   -------------------
   -- Test_Messages --
   -------------------

   procedure Test_Messages is
      use DNS.Messages;
      Name   : constant Name_Text := Name_Of ("Example.ORG");
      Query  : Octets (1 .. Query_Size (Name));
      Result : DNS.Messages.Answer;
   begin
      Put_Query (Query, 16#1234#, Name);
      Check ("query size", Query'Length = 12 + 13 + 4);
      Check ("query header",
             Query (1 .. 12) =
               (16#12#, 16#34#, 16#01#, 0, 0, 1, 0, 0, 0, 0, 0, 0));
      Check ("query name", Query (13 .. 25) = Wire ("example.org"));
      Check ("query type and class", Query (26 .. 29) = (0, 1, 0, 1));

      declare
         Reply : Builder := Answer_Header (16#1234#, "example.org", 16#8180#,
                                           1);
      begin
         Add_Record (Reply, Question_Pointer, 1, 300, (93, 184, 216, 34));
         Result := Parse (Contents (Reply), 16#1234#, Name);
         Check ("answer: address", Result.Kind = Address
                and then Result.Address = 16#5DB8_D822#
                and then Result.TTL = 300);
         Check ("answer: other identifier",
                Parse (Contents (Reply), 16#1235#, Name).Kind = Other_Query);
         Check ("answer: other name",
                Parse (Contents (Reply), 16#1234#, Name_Of ("example.com"))
                .Kind = Other_Query);

         for Last in 1 .. Reply.Last - 1 loop
            declare
               Kind : constant Answer_Kind :=
                 Parse (Reply.Data (1 .. Last), 16#1234#, Name).Kind;
            begin
               if Kind = Address then
                  Check ("answer cut at" & Index'Image (Last), False);
               end if;
            end;
         end loop;
         Check ("answer cut short: never an address", True);

         Reply.Data (3) := 16#01#;
         Check ("answer: not a response",
                Parse (Contents (Reply), 16#1234#, Name).Kind = Malformed);
      end;

      declare
         Reply : constant Builder :=
           Answer_Header (7, "EXAMPLE.org", 16#8180#, 0);
      begin
         Check ("answer: question in capitals, no records",
                Parse (Contents (Reply), 7, Name).Kind = No_Address);
      end;

      Check ("answer: name error",
             Parse (Contents (Answer_Header (7, "example.org", 16#8183#)),
                    7, Name).Kind = No_Such_Name);
      Check ("answer: server failure",
             Parse (Contents (Answer_Header (7, "example.org", 16#8182#)),
                    7, Name).Kind = Server_Failure);
      Check ("answer: truncated",
             Parse (Contents (Answer_Header (7, "example.org", 16#8380#)),
                    7, Name).Kind = Server_Failure);
      Check ("answer: too short",
             Parse ((16#12#, 16#34#, 16#81#), 16#1234#, Name).Kind
             = Malformed);

      --  An error with no question.

      declare
         Reply : Builder;
      begin
         Add_16 (Reply, 7);
         Add_16 (Reply, 16#8185#);
         Add (Reply, (0, 0, 0, 0, 0, 0, 0, 0));
         Check ("answer: refused, no question",
                Parse (Contents (Reply), 7, Name).Kind = Server_Failure);
      end;

      --  Aliases, in either order, and the least time to live.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 2);
      begin
         Add_Record (Reply, Question_Pointer, 5, 30, Wire ("www.Example.net"));
         Add_Record (Reply, Wire ("www.example.net"), 1, 50, (10, 0, 0, 1));
         Result := Parse (Contents (Reply), 9, Name);
         Check ("alias: address", Result.Kind = Address
                and then Result.Address = 16#0A00_0001#
                and then Result.TTL = 30);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 2);
      begin
         Add_Record (Reply, Wire ("www.example.net"), 1, 20, (10, 0, 0, 2));
         Add_Record (Reply, Question_Pointer, 5, 30, Wire ("www.example.net"));
         Result := Parse (Contents (Reply), 9, Name);
         Check ("alias after its address", Result.Kind = Address
                and then Result.Address = 16#0A00_0002#
                and then Result.TTL = 20);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
      begin
         Add_Record (Reply, Question_Pointer, 5, 30, Wire ("elsewhere.org"));
         Check ("alias with no address",
                Parse (Contents (Reply), 9, Name).Kind = No_Address);
      end;

      --  Aliases that loop: a -> b -> a.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 2);
      begin
         Add_Record (Reply, Question_Pointer, 5, 30, Wire ("b.org"));
         Add_Record (Reply, Wire ("b.org"), 5, 30, Question_Pointer);
         Check ("aliases that loop",
                Parse (Contents (Reply), 9, Name).Kind = No_Address);
      end;

      --  A record for another name, and one of another type.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 3);
      begin
         Add_Record (Reply, Wire ("other.org"), 1, 30, (1, 1, 1, 1));
         Add_Record (Reply, Question_Pointer, 16, 30, (3, 97, 98, 99));
         Add_Record (Reply, Question_Pointer, 1, 30, (2, 2, 2, 2));
         Result := Parse (Contents (Reply), 9, Name);
         Check ("other records passed over", Result.Kind = Address
                and then Result.Address = 16#0202_0202#);
      end;

      --  A time to live with its top bit set is 0.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
      begin
         Add_Record (Reply, Question_Pointer, 1, 16#8000_0001#, (2, 2, 2, 2));
         Result := Parse (Contents (Reply), 9, Name);
         Check ("time to live over 2**31", Result.Kind = Address
                and then Result.TTL = 0);
      end;

      --  Pointers that loop, and run off the end.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
      begin
         Add_Record (Reply, (16#C0#, Octet (Reply.Last)), 1, 30,
                     (2, 2, 2, 2));
         Check ("pointer to itself",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
      begin
         Add_Record (Reply, (16#C1#, 16#FF#), 1, 30, (2, 2, 2, 2));
         Check ("pointer past the end",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
      begin
         Add_Record (Reply, (16#80#, 0), 1, 30, (2, 2, 2, 2));
         Check ("reserved label type",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 2);
      begin
         Add_Record (Reply, Question_Pointer, 1, 30, (2, 2, 2, 2));
         Reply.Last := Reply.Last - 1;
         Check ("record data past the end",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 2);
      begin
         Add_Record (Reply, Wire ("other.org"), 1, 30, (2, 2, 2, 2));
         Check ("fewer records than counted",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      --  A label with a dot in it can't pass for two labels.

      declare
         Reply : Builder;
      begin
         Add_16 (Reply, 9);
         Add_16 (Reply, 16#8180#);
         Add (Reply, (0, 1, 0, 0, 0, 0, 0, 0));
         Add (Reply, (11, 101, 120, 97, 109, 112, 108, 101, 46, 111, 114,
                      103, 0));
         Add (Reply, (0, 1, 0, 1));
         Check ("label with a dot",
                Parse (Contents (Reply), 9, Name).Kind = Malformed);
      end;

      --  A long chain of pointers, each to the one before: the name is
      --  refused once it has followed Max_Pointers.

      declare
         Reply : Builder := Answer_Header (9, "example.org", 16#8180#, 1);
         First  : constant Index := Reply.Last + 1;
         Target : Index := First;
         Name2  : Name_Text;
         Next   : Index;
         Valid  : Boolean;
      begin
         Add (Reply, (1, 97, 0));
         for I in 1 .. Max_Pointers + 1 loop
            Add (Reply, (16#C0#, Octet (Target - 1)));
            Target := Reply.Last - 1;
         end loop;
         Read_Name (Contents (Reply), First + 3, Name2, Next, Valid);
         Check ("one pointer", Valid and then Image (Name2) = "a"
                and then Next = First + 5);
         Read_Name (Contents (Reply), Reply.Last - 1, Name2, Next, Valid);
         Check ("too many pointers", not Valid);
      end;
   end Test_Messages;

   ----------------
   -- Test_Names --
   ----------------

   procedure Test_Names is
      Name  : Name_Text;
      Valid : Boolean;
   begin
      Normalize ("Example.ORG.", Name, Valid);
      Check ("name: lower case, final dot", Valid
             and then Image (Name) = "example.org");
      Normalize ("a-b_c.d1", Name, Valid);
      Check ("name: hyphen, underscore, digit", Valid);
      Normalize ("", Name, Valid);
      Check ("name: empty", not Valid);
      Normalize (".", Name, Valid);
      Check ("name: the root", not Valid);
      Normalize ("a..b", Name, Valid);
      Check ("name: empty label", not Valid);
      Normalize (".a", Name, Valid);
      Check ("name: leading dot", not Valid);
      Normalize ("a b", Name, Valid);
      Check ("name: space", not Valid);
      Normalize ("a/b", Name, Valid);
      Check ("name: slash", not Valid);
      Normalize ((1 .. 63 => 'a') & ".b", Name, Valid);
      Check ("name: 63-character label", Valid);
      Normalize ((1 .. 64 => 'a') & ".b", Name, Valid);
      Check ("name: 64-character label", not Valid);

      declare
         Long : String (1 .. 253) := (others => 'a');
      begin
         for I in 1 .. 4 loop
            Long (I * 50) := '.';
         end loop;
         Normalize (Long, Name, Valid);
         Check ("name: 253 characters", Valid and then Name.Length = 253);
         Normalize (Long & "a", Name, Valid);
         Check ("name: 254 characters", not Valid);
      end;
   end Test_Names;

   -------------------
   -- Test_Resolver --
   -------------------

   procedure Test_Resolver is
      use DNS.Resolvers;
      Link    : aliased Recorder;
      Item    : Resolver (Link'Access);
      Name    : constant Name_Text := Name_Of ("example.org");
      Query   : Query_Id;
      Found   : Boolean;
      Address : IPv4_Address;
      Rnd     : constant Random_Function := Random'Unrestricted_Access;

      procedure Answer
        (Server : Server_Index;
         Flags  : Unsigned_16 := 16#8180#;
         TTL    : Unsigned_32 := 60;
         Text   : String := "example.org";
         At_Time : Time := 0);
      --  Give Item an answer to the last query sent.

      function Sent_Id return Unsigned_16;
      --  The identifier of the last query sent.

      ------------
      -- Answer --
      ------------

      procedure Answer
        (Server : Server_Index;
         Flags  : Unsigned_16 := 16#8180#;
         TTL    : Unsigned_32 := 60;
         Text   : String := "example.org";
         At_Time : Time := 0)
      is
         Reply : Builder :=
           Answer_Header
             (Sent_Id, Text, Flags,
              (if (Flags and 15) = 0 then 1 else 0));
      begin
         if (Flags and 15) = 0 then
            Add_Record (Reply, Question_Pointer, 1, TTL, (10, 0, 2, 99));
         end if;
         Receive (Item, At_Time, Server, Contents (Reply));
      end Answer;

      -------------
      -- Sent_Id --
      -------------

      function Sent_Id return Unsigned_16 is
      begin
         return Net.Get_16 (Link.Last, 1);
      end Sent_Id;

   begin
      Item.Set_Servers ((16#0A00_0203#, 16#0A00_0204#));
      Check ("resolver: two servers", Item.Servers'Length = 2);

      Item.Lookup (0, Name, Rnd, Query, Found, Address);
      Check ("lookup: query started", Query /= No_Query and then not Found
             and then Link.Sent = 1 and then Link.Server = 1
             and then Item.State (Query) = Waiting);
      Check ("lookup: query's identifier is random",
             Sent_Id = Next_Random);
      Check ("lookup: query's name",
             Link.Last (13 .. Link.Last_Size - 4) = Wire ("example.org"));

      declare
         Again : Query_Id;
      begin
         Item.Lookup (10, Name, Rnd, Again, Found, Address);
         Check ("lookup: the same name shares the query",
                Again = Query and then Link.Sent = 1);
      end;

      Check ("lookup: deadline", Item.Next_Deadline = Retry_Time);

      Answer (1, Text => "example.com");
      Check ("answer for another name ignored",
             Item.State (Query) = Waiting and then not Item.Has_Finished);

      Answer (1);
      Check ("answered", Item.State (Query) = Answered
             and then Item.Address (Query) = 16#0A00_0263#
             and then Item.Has_Finished
             and then Item.Find (Name) = Query
             and then Item.Next_Deadline = Time'Last);
      Item.Forget_Finished;
      Check ("forgotten", Item.Find (Name) = No_Query
             and then not Item.Has_Finished
             and then Item.Cache_Count = 1);

      Item.Lookup (59_999, Name, Rnd, Query, Found, Address);
      Check ("cached", Found and then Query = No_Query
             and then Address = 16#0A00_0263# and then Link.Sent = 1);

      Item.Lookup (60_000, Name, Rnd, Query, Found, Address);
      Check ("cache expired", not Found and then Query /= No_Query
             and then Link.Sent = 2);

      --  No answer: the next server, every Retry_Time, Rounds times each.

      Item.Tick (61_999);
      Check ("no retry before its time", Link.Sent = 2);
      Item.Tick (62_000);
      Check ("retry to the next server", Link.Sent = 3
             and then Link.Server = 2);
      Item.Tick (64_000);
      Check ("retry back to the first server", Link.Sent = 4
             and then Link.Server = 1);
      Item.Tick (66_000);
      Item.Tick (68_000);
      Item.Tick (70_000);
      Check ("six tries", Link.Sent = 7 and then Item.State (Query) = Waiting);
      Item.Tick (72_000);
      Check ("no answer", Link.Sent = 7 and then Item.State (Query) = Failed
             and then Item.Failure (Query) = No_Answer
             and then Item.Next_Deadline = Time'Last);
      Item.Forget_Finished;

      --  The expired answer is still in the cache, until its place is
      --  needed.

      Check ("expired answer kept", Item.Cache_Count = 1);
      Item.Empty_Cache;
      Check ("cache emptied", Item.Cache_Count = 0);

      --  A server that fails passes the query to the next at once.

      Item.Lookup (80_000, Name, Rnd, Query, Found, Address);
      Check ("lookup after a failure", Query /= No_Query
             and then Link.Sent = 8 and then Link.Server = 1);
      Answer (1, Flags => 16#8182#, At_Time => 80_100);
      Check ("server failure: next server", Link.Sent = 9
             and then Link.Server = 2
             and then Item.State (Query) = Waiting
             and then Item.Next_Deadline = 82_100);

      Answer (2, Flags => 16#8183#, At_Time => 80_200);
      Check ("name error", Item.State (Query) = Failed
             and then Item.Failure (Query) = No_Such_Name);
      Item.Forget_Finished;
      Check ("name error not cached", Item.Cache_Count = 0);

      --  An answer with no time to live is given, and not kept.

      Item.Lookup (90_000, Name, Rnd, Query, Found, Address);
      Answer (1, TTL => 0, At_Time => 90_001);
      Check ("time to live 0: answered", Item.State (Query) = Answered);
      Item.Forget_Finished;
      Check ("time to live 0: not cached", Item.Cache_Count = 0);

      --  A full table of queries.

      for I in 1 .. Max_Queries loop
         Item.Lookup
           (100_000, Name_Of ("n" & Character'Val (96 + I) & ".org"),
            Rnd, Query, Found, Address);
      end loop;
      Check ("eight queries", Query /= No_Query);
      Item.Lookup (100_000, Name, Rnd, Query, Found, Address);
      Check ("ninth query refused", Query = No_Query and then not Found);

      --  A restore empties the cache, and sends the queries again.

      Answer (2, Text => "nh.org", At_Time => 100_001);
      Item.Forget_Finished;
      Check ("cached before the restore", Item.Cache_Count = 1);
      declare
         Before : constant Natural := Link.Sent;
      begin
         Item.Restored (5);
         Check ("restore: cache emptied", Item.Cache_Count = 0);
         Check ("restore: queries due", Item.Next_Deadline = 5
                and then Link.Sent = Before);
         Item.Tick (5);
         Check ("restore: queries sent again from the first server",
                Link.Sent = Before + 7 and then Link.Server = 1);
      end;

      --  No name servers: wait for some, and fail after Server_Wait.

      declare
         Other : aliased Recorder;
         Idle  : Resolver (Other'Access);
      begin
         Idle.Lookup (0, Name, Rnd, Query, Found, Address);
         Check ("no servers: waiting", Query /= No_Query
                and then Other.Sent = 0
                and then Idle.Next_Deadline = Retry_Time);
         Idle.Tick (2_000);
         Check ("no servers: still waiting", Other.Sent = 0
                and then Idle.State (Query) = Waiting);
         Idle.Set_Servers ((1 => 16#0A00_0203#));
         Idle.Tick (4_000);
         Check ("servers given: sent", Other.Sent = 1);

         Idle.Set_Servers ((1 .. 0 => 0));
         Idle.Lookup (0, Name_Of ("b.org"), Rnd, Query, Found,
                         Address);
         for T in 1 .. 5 loop
            Idle.Tick (Time (T) * 2_000);
         end loop;
         Check ("no servers: no answer after ten seconds",
                Idle.State (Query) = Failed
                and then Idle.Failure (Query) = No_Answer);
      end;
   end Test_Resolver;

   ----------
   -- Wire --
   ----------

   function Wire (Text : String) return Octets is
      Result : Octets (1 .. Text'Length + 2);
      Label  : Index := 1;
      Last   : Index := 1;
   begin
      for Ch of Text loop
         if Ch = '.' then
            Result (Label) := Octet (Last - Label);
            Label := Last + 1;
         else
            Result (Last + 1) := Character'Pos (Ch);
         end if;
         Last := Last + 1;
      end loop;
      Result (Label) := Octet (Last - Label);
      Result (Last + 1) := 0;
      return Result;
   end Wire;

begin
   Test_Names;
   Test_Messages;
   Test_Resolver;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_DNS;
