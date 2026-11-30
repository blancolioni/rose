with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Random;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Devices.Network_Device.Client;
with Rose.Interfaces.Network.Host.Client;
with Rose.Interfaces.Network.Host.Server;
with Rose.Interfaces.Network.Local_Port;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Remote_Hosts.Server;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Network.Stack.Server;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

with Net.Addresses;
with Net.Echoes;
with Net.Ethernet;
with Net.Links;
with Net.Pings;

package body Net.Server is

   use type Rose.Words.Word_64;
   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_64;

   package Stack_Server renames Rose.Interfaces.Network.Stack.Server;
   package Hosts_Server renames Rose.Interfaces.Network.Remote_Hosts.Server;
   package Host_Server renames Rose.Interfaces.Network.Host.Server;

   Card_Signal_Bit  : constant := 8;
   Timer_Signal_Bit : constant := 9;

   Max_Name_Servers : constant := 4;
   Max_Hosts        : constant := 256;
   Max_Sets         : constant := 32;
   --  The Host objects, one for each address that Get_Host has been
   --  asked for, and the restricted Remote_Hosts objects, one for each
   --  network. They hold authority, not state (ADR 0007, section 3), and
   --  are kept for good.

   Milliseconds_Per_Tick : constant := 10;
   --  The kernel's tick is 10.000150 ms (the clock driver's
   --  Tick_Nanoseconds), which is near enough for ARP's deadlines.

   --  The card, as the link sees it.

   type Card_Device is limited new Net.Links.Frame_Device with null record;

   overriding procedure Send_Frame
     (Device : in out Card_Device;
      Frame  : Octets);
   --  Send Frame through the card. A frame that the card refuses is lost,
   --  as on the wire.

   --  The root object, Network.Stack: the whole network and its
   --  configuration (#297). It is told of a restore.

   type Stack_Object is limited new Stack_Server.Stack_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Stack_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Full_Access_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Remote_Hosts_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Local_Ports_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Configuration_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Status_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability;

   overriding function Get_Host
     (Item    : in out Stack_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;

   overriding function Restrict
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;

   overriding function Get_Local_Port
     (Item : in out Stack_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class;
   --  Fails until net has TCP (#301).

   overriding function Local_Address
     (Item : in out Stack_Object)
      return String;

   overriding function Prefix_Length
     (Item : in out Stack_Object)
      return Natural;

   overriding function Gateway
     (Item : in out Stack_Object)
      return String;

   overriding function Name_Server_Count
     (Item : in out Stack_Object)
      return Natural;

   overriding function Name_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String;

   overriding procedure Set_Static
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural;
      Gateway       : String);

   overriding procedure Add_Name_Server
     (Item    : in out Stack_Object;
      Address : String);

   overriding procedure Use_Dhcp (Item : in out Stack_Object);

   overriding procedure Renew_Lease (Item : in out Stack_Object);

   overriding procedure Restored (Item : in out Stack_Object);
   --  The hosts on the link may have changed while the system was down,
   --  so the neighbours are forgotten, and every echo that was waiting
   --  fails (ADR 0007, section 6). The address is kept; DHCP's
   --  INIT-REBOOT will confirm it (#299).

   --  A set of remote addresses, after Restrict: the addresses on the
   --  network Network / Length, or none if Empty.

   type Hosts_Object is limited new Hosts_Server.Remote_Hosts_Interface with
      record
         Network : IPv4_Address := Any_Address;
         Length  : Net.Prefix_Length := 0;
         Empty   : Boolean := False;
      end record;

   overriding function Remote_Hosts_Cap
     (Item : in out Hosts_Object)
      return Rose.Capabilities.Capability;

   overriding function Get_Host
     (Item    : in out Hosts_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;

   overriding function Restrict
     (Item          : in out Hosts_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;

   type Hosts_Access is access all Hosts_Object;

   --  One remote address, on any port.

   type Host_Object is limited new Host_Server.Host_Interface with
      record
         Target : IPv4_Address := Any_Address;
         Id     : Net.Echoes.Host_Id := 1;
      end record;

   overriding function Host_Cap
     (Item : in out Host_Object)
      return Rose.Capabilities.Capability;

   overriding function Address (Item : in out Host_Object) return String;

   overriding function Get_Service
     (Item : in out Host_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Service.Service_Object'Class;
   --  Fails until net has UDP or TCP (#298, #301).

   overriding function Echo
     (Item    : in out Host_Object;
      Timeout : Natural)
      return Natural;
   --  Send an echo request, and hold the call until the reply comes or
   --  Timeout milliseconds pass (#1072). Calls on one host are answered
   --  in the order they came in.

   type Host_Access is access all Host_Object;

   Context   : Rose.Server.Server_Context;
   Card      : Rose.Interfaces.Devices.Network_Device.Client
                 .Network_Device_Client;
   Device    : aliased Card_Device;
   Link      : aliased Net.Links.Link (Device'Access);
   Pinger    : Net.Pings.Pinger (Link'Access);
   The_Stack : aliased Stack_Object;
   Timer     : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Has_Card     : Boolean := False;
   Card_Signal  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Timer_Signal : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;

   Timer_Due : Time := Time'Last;
   --  When the earliest timer that is set will expire, or Time'Last if
   --  none is set. A timer that is no longer needed is left to expire:
   --  its signal makes the link look at its deadlines, which does no
   --  harm.

   Name_Servers      : array (1 .. Max_Name_Servers) of IPv4_Address :=
                         (others => Any_Address);
   Name_Server_Total : Natural := 0;

   Hosts      : array (1 .. Max_Hosts) of Host_Access := (others => null);
   Host_Count : Natural := 0;
   Sets       : array (1 .. Max_Sets) of Hosts_Access := (others => null);
   Set_Count  : Natural := 0;

   Unblocking : Boolean := False;
   --  Answer_Echoes is running Echo's held calls again: each takes its
   --  host's oldest echo if it has ended, rather than starting one.

   --  The test of a test install (self-tests on the kernel's command
   --  line): take QEMU's address, and ask for the gateway's.

   type Test_State is (Off, Waiting, Done);
   Test : Test_State := Off;

   procedure Answer_Echoes;
   --  Answer the held Echo calls of each host whose oldest echo has ended.

   procedure Check_Test;
   --  Report the gateway's address once the link knows it.

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean;
   --  True if Name is a word of the kernel's command line.

   function Host_For (Target : IPv4_Address) return Host_Access;
   --  The Host object for Target, made the first time it is asked for.
   --  Raises Constraint_Error if there are Max_Hosts already.

   function Host_In
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean;
      Text    : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class;
   --  Get_Host on the set Network / Length, or no set if Empty.

   function Image (Address : IPv4_Address) return String
     renames Net.Addresses.Image;

   function Now return Time;
   --  The kernel's tick count, in milliseconds.

   procedure On_Card_Signal;
   --  Frames have arrived: give each to the link.

   procedure On_Timer_Signal;
   --  A timer has expired: let the link and the pinger do what is due.

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   function Parse (Text : String) return IPv4_Address;
   --  Text as an address. Raises Constraint_Error if it isn't one, so that
   --  the call that gave it fails.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it.

   procedure Reschedule;
   --  Set a timer for the next deadline of the link or the pinger, unless
   --  one is set for that time or earlier.

   function Restricted
     (Network       : IPv4_Address;
      Length        : Net.Prefix_Length;
      Empty         : Boolean;
      Text          : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   --  Restrict on the set Network / Length, or no set if Empty.

   function Set_For
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean)
      return Hosts_Access;
   --  The Remote_Hosts object for a set, made the first time it is asked
   --  for. Raises Constraint_Error if there are Max_Sets already.

   procedure Start_Test;

   ---------------------
   -- Add_Name_Server --
   ---------------------

   overriding procedure Add_Name_Server
     (Item    : in out Stack_Object;
      Address : String)
   is
      pragma Unreferenced (Item);
      Server : constant IPv4_Address := Parse (Address);
   begin
      if Name_Server_Total = Max_Name_Servers then
         raise Constraint_Error with "net: too many name servers";
      end if;
      Name_Server_Total := Name_Server_Total + 1;
      Name_Servers (Name_Server_Total) := Server;
   end Add_Name_Server;

   -------------
   -- Address --
   -------------

   overriding function Address (Item : in out Host_Object) return String is
   begin
      return Image (Item.Target);
   end Address;

   -------------------
   -- Answer_Echoes --
   -------------------

   procedure Answer_Echoes is
   begin
      if not Pinger.Has_Ended then
         return;
      end if;

      Pinger.Clear_Ended;

      --  A call held for an echo whose caller has gone stays in the
      --  table until it is taken, which only another call on that host
      --  does, so the table can fill: Max_Echoes is the limit.

      for I in 1 .. Host_Count loop
         if Pinger.Oldest_Has_Ended (I) then
            Unblocking := True;
            Rose.Server.Unblock
              (Context, Rose.Interfaces.Network.Host.Echo_Endpoint,
               Host_Server.Identifier_Of (Context, Hosts (I)));
            Unblocking := False;
         end if;
      end loop;
   end Answer_Echoes;

   ----------------
   -- Check_Test --
   ----------------

   procedure Check_Test is
      MAC   : MAC_Address;
      Found : Boolean;
   begin
      if Test = Waiting then
         Link.Lookup (Link.Gateway, MAC, Found);
         if Found then
            Put_Line ("net test: gateway " & Image (Link.Gateway)
                      & " is at " & Net.Addresses.Image (MAC) & ": ok");
            Test := Done;
         end if;
      end if;
   end Check_Test;

   -----------------------
   -- Configuration_Cap --
   -----------------------

   overriding function Configuration_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Stack.Configuration_Interface));

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      Has_Console : constant Boolean := Open_Console;
      MAC         : Rose.Words.Word_64 := 0;
   begin
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Stack'Access);

      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);
      Card_Signal := Rose.System_Calls.Create_Signal_Cap (Card_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Signal_Bit, On_Timer_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Card_Signal_Bit, On_Card_Signal'Access);

      --  The card's process serves Network_Device with or without a
      --  card, and gives a MAC address of 0 without one.

      begin
         Rose.Interfaces.Devices.Network_Device.Client.Open
           (Card, Card_Cap);
         MAC := Card.Mac_Address;
      exception
         when others =>
            MAC := 0;
      end;

      Has_Card := MAC /= 0;
      if Has_Card then
         Link.Start (MAC_Address (MAC and 16#FFFF_FFFF_FFFF#));
         Card.Notify (Card_Signal);
      end if;

      --  Echo requests carry an identifier that someone off the path
      --  shouldn't guess, so that they can't forge replies (#1260).

      declare
         Random : System.Storage_Elements.Storage_Array (1 .. 2);
      begin
         Rose.Random.Fill (Random);
         Pinger.Start
           (Interfaces.Unsigned_16 (Random (1)) * 256
            + Interfaces.Unsigned_16 (Random (2)));
      end;

      Stack_Server.Publish (Context, The_Stack'Access);

      if Has_Card and then Has_Console
        and then Has_Argument (Command_Line_Cap, "self-tests")
      then
         Start_Test;
      end if;
   end Create_Server;

   ----------
   -- Echo --
   ----------

   overriding function Echo
     (Item    : in out Host_Object;
      Timeout : Natural)
      return Natural
   is
      use type Net.Echoes.Outcome;
   begin
      if Unblocking then
         declare
            Result     : Net.Echoes.Outcome;
            Round_Trip : Time;
         begin
            Pinger.Take_Oldest (Item.Id, Result, Round_Trip);
            case Result is
               when Net.Echoes.Waiting =>
                  Rose.Server.Block_Current_Request (Context);
                  return 0;
               when Net.Echoes.Replied =>
                  return Natural (Round_Trip);
               when Net.Echoes.Failed =>
                  raise Constraint_Error
                    with "net: " & Image (Item.Target) & " is unreachable";
               when Net.Echoes.Timed_Out =>
                  raise Constraint_Error
                    with "net: no reply from " & Image (Item.Target);
            end case;
         end;
      end if;

      declare
         Started : Boolean;
      begin
         Pinger.Echo
           (Now, Item.Id, Item.Target, Time (Timeout), Started);
         if not Started then
            raise Constraint_Error
              with "net: cannot send to " & Image (Item.Target);
         end if;
      end;

      Reschedule;
      Rose.Server.Block_Current_Request (Context);
      return 0;
   end Echo;

   ---------------------
   -- Full_Access_Cap --
   ---------------------

   overriding function Full_Access_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Full_Access_Interface));

   -------------
   -- Gateway --
   -------------

   overriding function Gateway
     (Item : in out Stack_Object)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Link.Has_Address and then Link.Gateway /= Any_Address then
         return Image (Link.Gateway);
      else
         return "";
      end if;
   end Gateway;

   --------------
   -- Get_Host --
   --------------

   overriding function Get_Host
     (Item    : in out Stack_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Host_In (Any_Address, 0, False, Address);
   end Get_Host;

   --------------
   -- Get_Host --
   --------------

   overriding function Get_Host
     (Item    : in out Hosts_Object;
      Address : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
   begin
      return Host_In (Item.Network, Item.Length, Item.Empty, Address);
   end Get_Host;

   --------------------
   -- Get_Local_Port --
   --------------------

   overriding function Get_Local_Port
     (Item : in out Stack_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class
   is (raise Program_Error with "net: no listening yet (#301)");

   -----------------
   -- Get_Service --
   -----------------

   overriding function Get_Service
     (Item : in out Host_Object;
      Port : Natural)
      return Rose.Interfaces.Network.Service.Service_Object'Class
   is (raise Program_Error with "net: no UDP or TCP yet (#298, #301)");

   ------------------
   -- Has_Argument --
   ------------------

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean
   is
      use System.Storage_Elements;
      use type Rose.Words.Word;

      Header_Size : constant := 8;
      --  A tag starts with its type and its size, each four bytes. The
      --  command line's text follows, ending with a zero byte.

      Tag    : Storage_Array (1 .. 512) := (others => 0);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Storage_Count;
      Start  : Storage_Offset;
   begin
      Rose.System_Calls.Initialize_Send (Params, Command_Line);
      Rose.System_Calls.Send_Buffer
        (Params, Tag'Length, Tag'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) <= Header_Size
      then
         return False;
      end if;

      Size :=
        Storage_Count'Min (Tag'Length, Storage_Count (Params.Data (0)));

      Start := Tag'First + Header_Size;
      while Start <= Size loop
         declare
            Finish : Storage_Offset := Start;
         begin
            while Finish <= Size
              and then Tag (Finish) /= 0
              and then Tag (Finish) /= Character'Pos (' ')
            loop
               Finish := Finish + 1;
            end loop;

            if Natural (Finish - Start) = Name'Length then
               declare
                  Same : Boolean := True;
               begin
                  for I in Name'Range loop
                     if Tag (Start + Storage_Offset (I - Name'First))
                       /= Character'Pos (Name (I))
                     then
                        Same := False;
                     end if;
                  end loop;
                  if Same then
                     return True;
                  end if;
               end;
            end if;

            exit when Finish > Size or else Tag (Finish) = 0;
            Start := Finish + 1;
         end;
      end loop;

      return False;
   end Has_Argument;

   --------------
   -- Host_Cap --
   --------------

   overriding function Host_Cap
     (Item : in out Host_Object)
      return Rose.Capabilities.Capability
   is (Host_Server.Cap_Of (Context, Item));

   --------------
   -- Host_For --
   --------------

   function Host_For (Target : IPv4_Address) return Host_Access is
   begin
      for I in 1 .. Host_Count loop
         if Hosts (I).Target = Target then
            return Hosts (I);
         end if;
      end loop;

      if Host_Count = Max_Hosts then
         raise Constraint_Error with "net: too many hosts";
      end if;

      Host_Count := Host_Count + 1;
      Hosts (Host_Count) :=
        new Host_Object'(Target => Target, Id => Host_Count);
      Host_Server.Attach (Context, Hosts (Host_Count));
      return Hosts (Host_Count);
   end Host_For;

   -------------
   -- Host_In --
   -------------

   function Host_In
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean;
      Text    : String)
      return Rose.Interfaces.Network.Host.Host_Object'Class
   is
      Target : constant IPv4_Address := Parse (Text);
   begin
      if Empty or else not Net.Addresses.On_Link (Target, Network, Length)
      then
         raise Constraint_Error with "net: " & Text & " is not allowed";
      end if;

      return Rose.Interfaces.Network.Host.Client.From_Cap
        (Host_Server.Cap_Of (Context, Host_For (Target).all));
   end Host_In;

   -------------------
   -- Local_Address --
   -------------------

   overriding function Local_Address
     (Item : in out Stack_Object)
      return String
   is
      pragma Unreferenced (Item);
   begin
      return (if Link.Has_Address then Image (Link.Address) else "");
   end Local_Address;

   ---------------------
   -- Local_Ports_Cap --
   ---------------------

   overriding function Local_Ports_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Local_Ports_Interface));

   -----------------
   -- Name_Server --
   -----------------

   overriding function Name_Server
     (Item  : in out Stack_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Index > Name_Server_Total then
         raise Constraint_Error with "net: no such name server";
      end if;
      return Image (Name_Servers (Index));
   end Name_Server;

   -----------------------
   -- Name_Server_Count --
   -----------------------

   overriding function Name_Server_Count
     (Item : in out Stack_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return Name_Server_Total;
   end Name_Server_Count;

   ---------
   -- Now --
   ---------

   function Now return Time is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Program_Error with "net: no tick count";
      end if;
      return (Time (Params.Data (0)) + Time (Params.Data (1)) * 2 ** 32)
        * Milliseconds_Per_Tick;
   end Now;

   --------------------
   -- On_Card_Signal --
   --------------------

   procedure On_Card_Signal is
      Frame : Octets (1 .. Net.Ethernet.Max_Frame_Size);
      Last  : Index;
   begin
      if not Has_Card then
         return;
      end if;

      loop
         Card.Receive_Frame (Frame, Last);
         exit when Last < Frame'First;
         Link.Receive_Frame (Now, Frame (1 .. Last));
      end loop;

      Check_Test;
      Answer_Echoes;
      Reschedule;
   end On_Card_Signal;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
      Current : constant Time := Now;
   begin
      Timer_Due := Time'Last;
      Link.Tick (Current);
      Pinger.Tick (Current);
      Check_Test;
      Answer_Echoes;
      Reschedule;
   end On_Timer_Signal;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Console_Writer_Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Rose.Standard_Streams.Set (Standard_Output => Params.Caps (0));
         return True;
      else
         return False;
      end if;
   end Open_Console;

   -----------
   -- Parse --
   -----------

   function Parse (Text : String) return IPv4_Address is
      Address : IPv4_Address;
      Valid   : Boolean;
   begin
      Net.Addresses.Parse (Text, Address, Valid);
      if not Valid then
         raise Constraint_Error with "net: not an address: " & Text;
      end if;
      return Address;
   end Parse;

   -------------------
   -- Prefix_Length --
   -------------------

   overriding function Prefix_Length
     (Item : in out Stack_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return (if Link.Has_Address then Link.Prefix else 0);
   end Prefix_Length;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      Ada.Text_IO.Put_Line (Text);
      Ada.Text_IO.Flush;
   end Put_Line;

   ----------------------
   -- Remote_Hosts_Cap --
   ----------------------

   overriding function Remote_Hosts_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Stack.Remote_Hosts_Interface));

   ----------------------
   -- Remote_Hosts_Cap --
   ----------------------

   overriding function Remote_Hosts_Cap
     (Item : in out Hosts_Object)
      return Rose.Capabilities.Capability
   is (Hosts_Server.Cap_Of (Context, Item));

   -----------------
   -- Renew_Lease --
   -----------------

   overriding procedure Renew_Lease (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin
      raise Program_Error with "net: no DHCP yet (#299)";
   end Renew_Lease;

   ----------------
   -- Reschedule --
   ----------------

   procedure Reschedule is
      Deadline : constant Time :=
        Time'Min (Link.Next_Deadline, Pinger.Next_Deadline);
   begin
      if Deadline = Time'Last or else Deadline >= Timer_Due then
         return;
      end if;

      declare
         Current : constant Time := Now;
         Wait    : constant Time :=
           (if Deadline > Current then Deadline - Current else 0)
           + Milliseconds_Per_Tick;
         --  A tick more, so that the deadline has passed when the timer
         --  expires, even after rounding.
         Handle  : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
           Timer.Set_Timer (Rose.Words.Word (Wait), Timer_Signal);
      begin

         --  The handle would only cancel the timer, and net lets its
         --  timers expire.

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
         Timer_Due := Deadline;
      end;
   end Reschedule;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin

      --  The kernel's tick count starts again at a restore, and the
      --  timers set before it were not saved, so every deadline starts
      --  again too.

      Link.Forget_Neighbours;
      Pinger.Fail_All;
      Timer_Due := Time'Last;
      Test := Off;

      --  The card's process was restored as well, and keeps the signal
      --  cap, but giving it again costs nothing.

      if Has_Card then
         Card.Notify (Card_Signal);
      end if;

      Answer_Echoes;
   end Restored;

   --------------
   -- Restrict --
   --------------

   overriding function Restrict
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Restricted (Any_Address, 0, False, Address, Prefix_Length);
   end Restrict;

   --------------
   -- Restrict --
   --------------

   overriding function Restrict
     (Item          : in out Hosts_Object;
      Address       : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
   begin
      return Restricted
        (Item.Network, Item.Length, Item.Empty, Address, Prefix_Length);
   end Restrict;

   ----------------
   -- Restricted --
   ----------------

   function Restricted
     (Network       : IPv4_Address;
      Length        : Net.Prefix_Length;
      Empty         : Boolean;
      Text          : String;
      Prefix_Length : Natural)
      return Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class
   is
      use Net.Addresses;
      Other : constant IPv4_Address := Parse (Text);
      Set   : Hosts_Access;
   begin
      if Prefix_Length > Net.Prefix_Length'Last then
         raise Constraint_Error with "net: the prefix is too long";
      end if;

      --  The addresses in both networks: the longer prefix's network if
      --  it is inside the other, and none if neither is inside the
      --  other.

      if Empty then
         Set := Set_For (Any_Address, 0, True);
      elsif Prefix_Length >= Length and then On_Link (Other, Network, Length)
      then
         Set := Set_For
           (Other and Mask (Prefix_Length), Prefix_Length, False);
      elsif Prefix_Length < Length
        and then On_Link (Network, Other, Prefix_Length)
      then
         Set := Set_For (Network and Mask (Length), Length, False);
      else
         Set := Set_For (Any_Address, 0, True);
      end if;

      return Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
        (Hosts_Server.Cap_Of (Context, Set.all));
   end Restricted;

   ----------------
   -- Send_Frame --
   ----------------

   overriding procedure Send_Frame
     (Device : in out Card_Device;
      Frame  : Octets)
   is
      pragma Unreferenced (Device);
   begin
      Card.Send_Frame (Frame);
   exception
      when others =>
         null;
   end Send_Frame;

   -------------
   -- Set_For --
   -------------

   function Set_For
     (Network : IPv4_Address;
      Length  : Net.Prefix_Length;
      Empty   : Boolean)
      return Hosts_Access
   is
   begin
      for I in 1 .. Set_Count loop
         if Sets (I).Empty = Empty
           and then (Empty
                     or else (Sets (I).Network = Network
                              and then Sets (I).Length = Length))
         then
            return Sets (I);
         end if;
      end loop;

      if Set_Count = Max_Sets then
         raise Constraint_Error with "net: too many host sets";
      end if;

      Set_Count := Set_Count + 1;
      Sets (Set_Count) :=
        new Hosts_Object'
          (Network => Network, Length => Length, Empty => Empty);
      Hosts_Server.Attach (Context, Sets (Set_Count));
      return Sets (Set_Count);
   end Set_For;

   ----------------
   -- Set_Static --
   ----------------

   overriding procedure Set_Static
     (Item          : in out Stack_Object;
      Address       : String;
      Prefix_Length : Natural;
      Gateway       : String)
   is
      pragma Unreferenced (Item);
      Own    : constant IPv4_Address := Parse (Address);
      Router : constant IPv4_Address :=
        (if Gateway = "" then Any_Address else Parse (Gateway));
   begin
      if Own = Any_Address then
         raise Constraint_Error with "net: 0.0.0.0 is not an address";
      elsif Prefix_Length > Net.Prefix_Length'Last then
         raise Constraint_Error with "net: the prefix is too long";
      end if;

      Name_Server_Total := 0;
      Link.Set_Address (Own, Prefix_Length, Router);
      Reschedule;
   end Set_Static;

   ---------------
   -- Stack_Cap --
   ---------------

   overriding function Stack_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of (Context, Item));

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------
   -- Start_Test --
   ----------------

   procedure Start_Test is
   begin
      The_Stack.Set_Static ("10.0.2.15", 24, "10.0.2.2");
      Put_Line ("net test: address " & The_Stack.Local_Address
                & " via " & The_Stack.Gateway & ": ok");
      Test := Waiting;
      Link.Probe (Now, Link.Gateway);
      Reschedule;
   end Start_Test;

   ----------------
   -- Status_Cap --
   ----------------

   overriding function Status_Cap
     (Item : in out Stack_Object)
      return Rose.Capabilities.Capability
   is (Stack_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Network.Stack.Status_Interface));

   --------------
   -- Use_Dhcp --
   --------------

   overriding procedure Use_Dhcp (Item : in out Stack_Object) is
      pragma Unreferenced (Item);
   begin
      raise Program_Error with "net: no DHCP yet (#299)";
   end Use_Dhcp;

end Net.Server;
