with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.System_Calls;
with Rose.Timer_Waits;
with Rose.Interfaces.Files.Scheme.Client;
with Rose.Interfaces.Network.Connection;
with Rose.Interfaces.Network.Datagram;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Http.Client;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Time.Timer.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;

with Tests.Registry;

package body Tests.Network is

   use type Rose.Capabilities.Capability;
   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Offset;

   Gateway     : constant String := "10.0.2.2";
   Nobody      : constant String := "10.0.2.99";
   Name_Server : constant String := "10.0.2.3";
   Echo_Server : constant String := "10.0.2.100";

   Datagram_Bit : constant := 17;
   --  The signal bit that the datagram endpoint is Notified with. The
   --  signal and timer tests have bits 9 to 16, and Rose.Timer_Waits 8,
   --  which discards this one if it arrives while it waits.

   function Network_Ready return Boolean;
   --  Whether the roles and an address are there: if not, report why the
   --  test is skipped.

   No_Address : Boolean := False;
   --  Set when Network_Ready has waited for an address and found none, so
   --  that the tests after the first are skipped at once, not after five
   --  seconds each (#1439).

   ---------------------
   -- Connection_Test --
   ---------------------

   function Connection_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Network connection test");

      if not Network_Ready then
         return True;
      end if;

      declare
         use Ada.Streams;

         Hosts : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client renames
             Tests.Registry.Remote_Hosts_Client.all;
      begin
         declare
            Host       : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host (Echo_Server);
            Service    : Rose.Interfaces.Network.Service.Service_Object'Class
              := Host.Get_Service (7);
            Connection : Rose.Interfaces.Network.Connection
              .Connection_Object'Class := Service.Connect;
            Message    : Stream_Element_Array (1 .. 3_000);
            Reply      : Stream_Element_Array (1 .. 3_000) := (others => 0);
            Got        : Stream_Element_Offset := 0;
            Last       : Stream_Element_Offset;
         begin
            for I in Message'Range loop
               Message (I) := Stream_Element (I mod 251);
            end loop;

            Connection.Write (Message);
            while Got < Reply'Last loop
               Connection.Read (Reply (Got + 1 .. Reply'Last), Last);
               exit when Last <= Got;
               Got := Last;
            end loop;

            Check ("the echo gave" & Natural'Image (Natural (Got))
                   & " of 3000 bytes",
                   Got = Reply'Last);
            Check ("the echo differs", Reply = Message);

            Connection.Release;
            begin
               Connection.Write (Message (1 .. 1));
               Check ("a write after Release", False);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("the connection to " & Echo_Server & " port 7 failed",
                      False);
         end;

         declare
            Host    : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host (Gateway);
            Service : Rose.Interfaces.Network.Service.Service_Object'Class :=
              Host.Get_Service (1);
         begin
            declare
               Connection : Rose.Interfaces.Network.Connection
                 .Connection_Object'Class := Service.Connect;
               pragma Unreferenced (Connection);
            begin
               Check ("a connection to " & Gateway & " port 1", False);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end;

      return Passed;
   end Connection_Test;

   -------------------
   -- Datagram_Test --
   -------------------

   function Datagram_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Network datagram test");

      if not Network_Ready then
         return True;
      elsif Tests.Registry.Timer = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no timer)");
         return True;
      elsif Rose.System_Calls.Create_Signal_Capability
        = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no Create_Signal cap)");
         return True;
      end if;

      declare
         use Ada.Streams;

         Hosts : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client renames
             Tests.Registry.Remote_Hosts_Client.all;
         Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client renames
           Tests.Registry.Timer_Client.all;
         Host  : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Hosts.Get_Host (Name_Server);

         --  A query for the root's name servers (RFC 1035): the
         --  identifier, recursion desired, one question, the root's
         --  empty name, type NS and class IN.

         Query : constant Stream_Element_Array (1 .. 17) :=
           (16#12#, 16#98#, 16#01#, 16#00#, 0, 1, 0, 0, 0, 0, 0, 0,
            0, 0, 2, 0, 1);
      begin
         declare
            Service : Rose.Interfaces.Network.Service.Service_Object'Class
              := Host.Get_Service (53);
            Datagram : Rose.Interfaces.Network.Datagram.Datagram_Object'Class
              := Service.Open_Datagram;
            Reply    : Stream_Element_Array (1 .. 512);
            Last     : Stream_Element_Offset := 0;
         begin
            Datagram.Notify
              (Rose.System_Calls.Create_Signal_Cap (Datagram_Bit));
            Datagram.Receive (Reply, Last);
            Check ("a datagram before the query", Last < Reply'First);

            Datagram.Send (Query);
            for Attempt in 1 .. 50 loop
               Datagram.Receive (Reply, Last);
               exit when Last >= Reply'First;
               Rose.Timer_Waits.Wait (Timer, 100);
            end loop;

            Check ("no answer from " & Name_Server, Last >= 4);
            if Last >= 4 then
               Check ("an answer to another query",
                      Reply (1 .. 2) = Query (1 .. 2)
                      and then (Reply (3) and 16#80#) /= 0);
            end if;

            Datagram.Release;
            begin
               Datagram.Send (Query);
               Check ("a datagram sent after Release", False);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("the datagram endpoint failed", False);
         end;

         begin
            declare
               Service : Rose.Interfaces.Network.Service.Service_Object'Class
                 := Host.Get_Service (0);
               pragma Unreferenced (Service);
            begin
               Check ("a service on port 0", False);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end;

      return Passed;
   end Datagram_Test;

   ---------------
   -- Echo_Test --
   ---------------

   function Echo_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      function Refuses
        (Hosts   : in out Rose.Interfaces.Network.Remote_Hosts
           .Remote_Hosts_Object'Class;
         Address : String)
         return Boolean;
      --  Whether Hosts.Get_Host (Address) fails.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      -------------
      -- Refuses --
      -------------

      function Refuses
        (Hosts   : in out Rose.Interfaces.Network.Remote_Hosts
           .Remote_Hosts_Object'Class;
         Address : String)
         return Boolean
      is
      begin
         declare
            Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host (Address);
            pragma Unreferenced (Host);
         begin
            return False;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            return True;
      end Refuses;

   begin
      Ada.Text_IO.Put ("Network echo test");

      if not Network_Ready then
         return True;
      end if;

      --  QEMU's DHCP server gives its gateway and its DNS forwarder
      --  (#299).

      declare
         Status : Rose.Interfaces.Network.Status.Client.Status_Client renames
           Tests.Registry.Network_Status_Client.all;
      begin
         Check ("the gateway is " & Status.Gateway,
                Status.Gateway = Gateway);
         Check ("no name server", Status.Name_Server_Count >= 1);
         if Status.Name_Server_Count >= 1 then
            Check ("the name server is " & Status.Name_Server (1),
                   Status.Name_Server (1) = Name_Server);
         end if;
      end;

      declare
         Hosts : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client renames
             Tests.Registry.Remote_Hosts_Client.all;
      begin
         declare
            Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host (Gateway);
         begin
            Check ("the host's address is " & Host.Address,
                   Host.Address = Gateway);
            declare
               Round_Trip : constant Natural := Host.Echo (2_000);
            begin
               Check ("a round trip of more than the timeout",
                      Round_Trip <= 2_000);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("no echo from the gateway", False);
         end;

         declare
            Home : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host ("127.0.0.1");
         begin
            Check ("a round trip to 127.0.0.1 of more than the timeout",
                   Home.Echo (2_000) <= 2_000);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("no echo from 127.0.0.1", False);
         end;

         Check ("an address that doesn't parse",
                Refuses (Hosts, "10.0.2"));

         declare
            Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Hosts.Get_Host (Nobody);
         begin
            declare
               Round_Trip : constant Natural := Host.Echo (60_000);
               pragma Unreferenced (Round_Trip);
            begin
               Check ("an echo from nobody", False);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         declare
            Local : Rose.Interfaces.Network.Remote_Hosts
              .Remote_Hosts_Object'Class :=
                Hosts.Restrict ("10.0.2.0", 24);
         begin
            Check ("a restricted set gives the gateway",
                   not Refuses (Local, Gateway));
            Check ("a restricted set refuses 8.8.8.8",
                   Refuses (Local, "8.8.8.8"));

            declare
               Outside : Rose.Interfaces.Network.Remote_Hosts
                 .Remote_Hosts_Object'Class :=
                   Local.Restrict ("192.168.0.0", 16);
            begin
               Check ("a set outside the network refuses the gateway",
                      Refuses (Outside, Gateway));
            end;
         end;
      end;

      return Passed;
   end Echo_Test;


   ---------------
   -- Http_Test --
   ---------------

   function Http_Test return Boolean is
      use Ada.Streams;

      Fixture : constant String := "http://" & Echo_Server;
      Hello   : constant String :=
        "Hello from the http fixture." & Character'Val (10);
      Passed  : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      function Big_Line (Index : Positive) return String;
      --  Line Index of /big: its number in five digits, 34 x's and a line
      --  feed, 40 characters, as scripts/http-fixture.sh writes it.

      function Read_All
        (Scheme    : in out Rose.Interfaces.Files.Scheme.Client
           .Scheme_Client;
         Reference : String;
         Body_Text : out Ada.Strings.Unbounded.Unbounded_String)
         return Boolean;
      --  Read the whole of what Reference names into Body_Text, and
      --  release the reader. False, with Body_Text empty, if any of it
      --  fails.

      function Resolves
        (Scheme    : in out Rose.Interfaces.Files.Scheme.Client
           .Scheme_Client;
         Reference : String)
         return Boolean;
      --  Whether Get_Readable gives something for Reference.

      --------------
      -- Big_Line --
      --------------

      function Big_Line (Index : Positive) return String is
         Number : String (1 .. 5) := "00000";
         Rest   : Natural := Index;
      begin
         for I in reverse Number'Range loop
            Number (I) := Character'Val (Character'Pos ('0') + Rest mod 10);
            Rest := Rest / 10;
         end loop;
         return Number & (1 .. 34 => 'x') & Character'Val (10);
      end Big_Line;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      --------------
      -- Read_All --
      --------------

      function Read_All
        (Scheme    : in out Rose.Interfaces.Files.Scheme.Client
           .Scheme_Client;
         Reference : String;
         Body_Text : out Ada.Strings.Unbounded.Unbounded_String)
         return Boolean
      is
         use Ada.Strings.Unbounded;
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Opened : Boolean := False;
      begin
         Body_Text := Null_Unbounded_String;

         declare
            Readable : Rose.Interfaces.Streams.Readable.Readable_Object'Class
              := Scheme.Get_Readable (Reference);
            Source   : Rose.Interfaces.Streams.Readable.Client
              .Readable_Client;
         begin
            Rose.Interfaces.Streams.Readable.Client.Open
              (Source, Readable.Readable_Cap);
            declare
               New_Reader : Rose.Interfaces.Streams.Releasable_Reader
                 .Releasable_Reader_Object'Class := Source.Open_Reader;
            begin
               Rose.Interfaces.Streams.Releasable_Reader.Client.Open
                 (Reader, New_Reader.Releasable_Reader_Cap);
               Opened := True;
            end;
         end;

         loop
            declare
               Buffer : Stream_Element_Array (1 .. 1024);
               Last   : Stream_Element_Offset;
            begin
               Reader.Read (Buffer, Last);
               exit when Last < Buffer'First;
               for I in Buffer'First .. Last loop
                  Append (Body_Text, Character'Val (Buffer (I)));
               end loop;
            end;
         end loop;

         Reader.Release;
         return True;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Body_Text := Null_Unbounded_String;
            if Opened then
               begin
                  Reader.Release;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;
            end if;
            return False;
      end Read_All;

      --------------
      -- Resolves --
      --------------

      function Resolves
        (Scheme    : in out Rose.Interfaces.Files.Scheme.Client
           .Scheme_Client;
         Reference : String)
         return Boolean
      is
      begin
         declare
            Readable : Rose.Interfaces.Streams.Readable.Readable_Object'Class
              := Scheme.Get_Readable (Reference);
            pragma Unreferenced (Readable);
         begin
            return True;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            return False;
      end Resolves;

   begin
      Ada.Text_IO.Put ("Network http test");

      if not Network_Ready then
         return True;
      elsif Tests.Registry.Http = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no http)");
         return True;
      end if;

      declare
         use Ada.Strings.Unbounded;
         Root     : Rose.Interfaces.Network.Http.Client.Http_Client renames
           Tests.Registry.Http_Client.all;
         Hosts    : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client renames
             Tests.Registry.Remote_Hosts_Client.all;
         Resolver : Rose.Interfaces.Network.Resolver.Client.Resolver_Client
           renames Tests.Registry.Resolver_Client.all;
         Made     : Rose.Interfaces.Files.Scheme.Scheme_Object'Class :=
           Root.Get_Scheme (Hosts, Resolver);
         Scheme   : Rose.Interfaces.Files.Scheme.Client.Scheme_Client :=
           Rose.Interfaces.Files.Scheme.Client.From_Cap (Made.Scheme_Cap);
         Got      : Unbounded_String;
         Big      : Unbounded_String;
      begin
         for I in 1 .. 500 loop
            Append (Big, Big_Line (I));
         end loop;

         Check ("hello.txt can't be read",
                Read_All (Scheme, Fixture & "/hello.txt", Got));
         Check ("hello.txt is '" & To_String (Got) & "'", Got = Hello);
         Check ("hello.txt can't be read a second time",
                Read_All (Scheme, Fixture & "/hello.txt", Got)
                and then Got = Hello);

         --  The same response in parts, so that the head takes two reads
         --  and ends where a read ends (#1640, idle#93).

         Check ("split isn't hello.txt",
                Read_All (Scheme, Fixture & "/split", Got)
                and then Got = Hello);
         Check ("HTTP://...:80/hello.txt#top isn't hello.txt",
                Read_All (Scheme, "HTTP://" & Echo_Server
                          & ":80/hello.txt#top", Got)
                and then Got = Hello);
         Check ("big can't be read", Read_All (Scheme, Fixture & "/big", Got));
         Check ("big has" & Natural'Image (Length (Got)) & " bytes",
                Length (Got) = Length (Big));
         Check ("big isn't its lines", Got = Big);
         Check ("a 404 can be read",
                not Read_All (Scheme, Fixture & "/missing", Got));
         Check ("a refused connection can be read",
                not Read_All (Scheme, "http://" & Gateway & ":1/", Got));
         Check ("nothing.invalid resolves",
                not Resolves (Scheme, "http://nothing.invalid/"));
         Check ("ftp:// resolves",
                not Resolves (Scheme, "ftp://" & Echo_Server & "/"));
         Check ("port 0 resolves",
                not Resolves (Scheme, Fixture & ":0/"));
         Check ("a user name resolves",
                not Resolves (Scheme, "http://user@" & Echo_Server & "/"));
         Check ("an https URL resolves in the http scheme",
                not Resolves (Scheme, "https://" & Echo_Server & "/"));

         --  The https scheme (ADR 0071, section 3; #1866) can't be made
         --  without anchors. Made with some, here a URL of the fixture,
         --  which http doesn't read, it resolves https URLs and refuses
         --  http ones. A transfer of the fixture's plain http fails, as
         --  its address isn't a name that a certificate can be for.

         declare
            No_Anchors : Rose.Interfaces.Streams.Readable.Client
              .Readable_Client :=
                Rose.Interfaces.Streams.Readable.Client.From_Cap
                  (Rose.Capabilities.Null_Capability);
         begin
            declare
               Refused : constant Rose.Interfaces.Files.Scheme
                 .Scheme_Object'Class :=
                   Root.Get_Secure_Scheme (Hosts, Resolver, No_Anchors);
               pragma Unreferenced (Refused);
            begin
               Check ("an https scheme was made without anchors", False);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         declare
            Anchors : Rose.Interfaces.Streams.Readable
              .Readable_Object'Class :=
                Scheme.Get_Readable (Fixture & "/hello.txt");
            Secure  : constant Rose.Interfaces.Files.Scheme
              .Scheme_Object'Class :=
                Root.Get_Secure_Scheme (Hosts, Resolver, Anchors);
            Web     : Rose.Interfaces.Files.Scheme.Client.Scheme_Client :=
              Rose.Interfaces.Files.Scheme.Client.From_Cap
                (Secure.Scheme_Cap);
         begin
            Check ("an https URL doesn't resolve in the https scheme",
                   Resolves (Web, "https://" & Echo_Server & "/hello.txt"));
            Check ("an http URL resolves in the https scheme",
                   not Resolves (Web, Fixture & "/hello.txt"));
            Check ("https to an address can be read",
                   not Read_All
                     (Web, "https://" & Echo_Server & ":80/hello.txt", Got));
         end;
      end;

      return Passed;
   end Http_Test;

   -------------------
   -- Network_Ready --
   -------------------

   function Network_Ready return Boolean is
   begin
      if Tests.Registry.Remote_Hosts = Rose.Capabilities.Null_Capability
        or else Tests.Registry.Network_Status
          = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no network)");
         return False;
      end if;

      if No_Address then
         Ada.Text_IO.Put (" (skipped: no address)");
         return False;
      end if;

      --  DHCP may still be at work just after boot (#299), so wait for
      --  an address for up to five seconds, when there is a timer. One
      --  timer client serves every wait: each new client loads the
      --  timer's caps again, and keeps them, and fifty waits a test
      --  filled run_self_tests' cap table (#1439).

      declare
         Status : Rose.Interfaces.Network.Status.Client.Status_Client renames
           Tests.Registry.Network_Status_Client.all;
         Timer  : Rose.Interfaces.Time.Timer.Client.Timer_Client renames
           Tests.Registry.Timer_Client.all;
      begin
         for Attempt in 1 .. 50 loop
            exit when Status.Local_Address /= ""
              or else Tests.Registry.Timer
                = Rose.Capabilities.Null_Capability
              or else Rose.System_Calls.Create_Signal_Capability
                = Rose.Capabilities.Null_Capability;
            Rose.Timer_Waits.Wait (Timer, 100);
         end loop;

         if Status.Local_Address = "" then
            No_Address := True;
            Ada.Text_IO.Put (" (skipped: no address)");
            return False;
         end if;
      end;

      return True;
   end Network_Ready;

   -------------------
   -- Resolver_Test --
   -------------------

   function Resolver_Test return Boolean is
      Passed : Boolean := True;

      function Address_Of
        (Resolver : in out Rose.Interfaces.Network.Resolver.Client
           .Resolver_Client;
         Name     : String)
         return String;
      --  The address that Resolver.Resolve (Name) gives, or "" if it
      --  fails.

      procedure Check (Name : String; Ok : Boolean);

      ----------------
      -- Address_Of --
      ----------------

      function Address_Of
        (Resolver : in out Rose.Interfaces.Network.Resolver.Client
           .Resolver_Client;
         Name     : String)
         return String
      is
      begin
         declare
            Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
              Resolver.Resolve (Name);
         begin
            return Host.Address;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            return "";
      end Address_Of;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Network resolver test");

      if not Network_Ready then
         return True;
      elsif Tests.Registry.Resolver = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no resolver)");
         return True;
      end if;

      declare
         Resolver : Rose.Interfaces.Network.Resolver.Client.Resolver_Client
           renames Tests.Registry.Resolver_Client.all;
         Gate     : constant String := Address_Of (Resolver, Gateway);
         First    : constant String := Address_Of (Resolver, "example.org");
         Again    : constant String :=
           Address_Of (Resolver, "Example.ORG.");
         Invalid  : constant String :=
           Address_Of (Resolver, "nothing.invalid");
         Empty    : constant String :=
           Address_Of (Resolver, "example..org");
      begin
         Check ("an address resolves to '" & Gate & "'", Gate = Gateway);
         Check ("example.org has no address", First /= "");
         Check ("example.org is '" & Again & "' the second time",
                Again = First);
         Check ("nothing.invalid has an address", Invalid = "");
         Check ("a name with an empty label", Empty = "");
      end;

      return Passed;
   end Resolver_Test;

end Tests.Network;
