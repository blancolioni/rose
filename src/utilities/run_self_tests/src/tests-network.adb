with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Objects;

with Tests.Registry;

package body Tests.Network is

   use type Rose.Capabilities.Capability;

   Gateway : constant String := "10.0.2.2";
   Nobody  : constant String := "10.0.2.99";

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

      if Tests.Registry.Remote_Hosts = Rose.Capabilities.Null_Capability
        or else Tests.Registry.Network_Status
          = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no network)");
         return True;
      end if;

      declare
         Status : Rose.Interfaces.Network.Status.Client.Status_Client :=
           Rose.Interfaces.Network.Status.Client.From_Cap
             (Tests.Registry.Network_Status);
      begin
         if Status.Local_Address = "" then
            Ada.Text_IO.Put (" (skipped: no address)");
            return True;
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

end Tests.Network;
