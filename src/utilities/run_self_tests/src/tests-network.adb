with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.System_Calls;
with Rose.Timer_Waits;
with Rose.Interfaces.Network.Connection;
with Rose.Interfaces.Network.Datagram;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Time.Timer.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Objects;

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
           .Remote_Hosts_Client :=
             Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
               (Tests.Registry.Remote_Hosts);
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
           .Remote_Hosts_Client :=
             Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
               (Tests.Registry.Remote_Hosts);
         Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client :=
           Rose.Interfaces.Time.Timer.Client.From_Cap
             (Tests.Registry.Timer);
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
         Status : Rose.Interfaces.Network.Status.Client.Status_Client :=
           Rose.Interfaces.Network.Status.Client.From_Cap
             (Tests.Registry.Network_Status);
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
           .Remote_Hosts_Client :=
             Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
               (Tests.Registry.Remote_Hosts);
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

      --  DHCP may still be at work just after boot (#299), so wait for
      --  an address for up to five seconds, when there is a timer.

      declare
         Status : Rose.Interfaces.Network.Status.Client.Status_Client :=
           Rose.Interfaces.Network.Status.Client.From_Cap
             (Tests.Registry.Network_Status);
      begin
         for Attempt in 1 .. 50 loop
            exit when Status.Local_Address /= ""
              or else Tests.Registry.Timer
                = Rose.Capabilities.Null_Capability
              or else Rose.System_Calls.Create_Signal_Capability
                = Rose.Capabilities.Null_Capability;
            declare
               Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client :=
                 Rose.Interfaces.Time.Timer.Client.From_Cap
                   (Tests.Registry.Timer);
            begin
               Rose.Timer_Waits.Wait (Timer, 100);
            end;
         end loop;

         if Status.Local_Address = "" then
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
         Resolver : Rose.Interfaces.Network.Resolver.Client.Resolver_Client :=
           Rose.Interfaces.Network.Resolver.Client.From_Cap
             (Tests.Registry.Resolver);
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
