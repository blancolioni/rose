with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Devices.Network_Device.Client;
with Rose.Interfaces.Network.Configuration.Server;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

with Net.Addresses;
with Net.Ethernet;
with Net.Links;

package body Net.Server is

   use type Rose.Words.Word_64;
   use type Interfaces.Unsigned_64;

   Card_Signal_Bit  : constant := 8;
   Timer_Signal_Bit : constant := 9;

   Max_Name_Servers : constant := 4;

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

   --  The one object, which is the configuration and the status, and is
   --  told of a restore.

   type Configuration_Object is limited new
     Rose.Interfaces.Network.Configuration.Server.Configuration_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Configuration_Cap
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability;

   overriding function Status_Cap
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability;

   overriding function Local_Address
     (Item : in out Configuration_Object)
      return String;

   overriding function Prefix_Length
     (Item : in out Configuration_Object)
      return Natural;

   overriding function Gateway
     (Item : in out Configuration_Object)
      return String;

   overriding function Name_Server_Count
     (Item : in out Configuration_Object)
      return Natural;

   overriding function Name_Server
     (Item  : in out Configuration_Object;
      Index : Positive)
      return String;

   overriding procedure Set_Static
     (Item          : in out Configuration_Object;
      Address       : String;
      Prefix_Length : Natural;
      Gateway       : String);

   overriding procedure Add_Name_Server
     (Item    : in out Configuration_Object;
      Address : String);

   overriding procedure Use_Dhcp (Item : in out Configuration_Object);

   overriding procedure Renew_Lease (Item : in out Configuration_Object);

   overriding procedure Restored (Item : in out Configuration_Object);
   --  The hosts on the link may have changed while the system was down,
   --  so the neighbours are forgotten. The address is kept (ADR 0007,
   --  section 6); DHCP's INIT-REBOOT will confirm it (#299).

   Context           : Rose.Server.Server_Context;
   Card              : Rose.Interfaces.Devices.Network_Device.Client
                         .Network_Device_Client;
   Device            : aliased Card_Device;
   Link              : Net.Links.Link (Device'Access);
   The_Configuration : aliased Configuration_Object;
   Timer             : Rose.Interfaces.Time.Timer.Client.Timer_Client;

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

   --  The test of a test install (self-tests on the kernel's command
   --  line): take QEMU's address, and ask for the gateway's.

   type Test_State is (Off, Waiting, Done);
   Test : Test_State := Off;

   procedure Check_Test;
   --  Report the gateway's address once the link knows it.

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean;
   --  True if Name is a word of the kernel's command line.

   function Image (Address : IPv4_Address) return String
     renames Net.Addresses.Image;

   function Now return Time;
   --  The kernel's tick count, in milliseconds.

   procedure On_Card_Signal;
   --  Frames have arrived: give each to the link.

   procedure On_Timer_Signal;
   --  A timer has expired: let the link do what is due.

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   function Parse (Text : String) return IPv4_Address;
   --  Text as an address. Raises Constraint_Error if it isn't one, so that
   --  the call that gave it fails.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it.

   procedure Reschedule;
   --  Set a timer for the link's next deadline, unless one is set for
   --  that time or earlier.

   procedure Start_Test;

   ---------------------
   -- Add_Name_Server --
   ---------------------

   overriding procedure Add_Name_Server
     (Item    : in out Configuration_Object;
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
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Network.Configuration.Server.Cap_Of (Context, Item));

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      Has_Console : constant Boolean := Open_Console;
      MAC         : Rose.Words.Word_64 := 0;
   begin
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Configuration'Access);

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

      Rose.Interfaces.Network.Configuration.Server.Publish
        (Context, The_Configuration'Access);

      if Has_Card and then Has_Console
        and then Has_Argument (Command_Line_Cap, "self-tests")
      then
         Start_Test;
      end if;
   end Create_Server;

   -------------
   -- Gateway --
   -------------

   overriding function Gateway
     (Item : in out Configuration_Object)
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

   -------------------
   -- Local_Address --
   -------------------

   overriding function Local_Address
     (Item : in out Configuration_Object)
      return String
   is
      pragma Unreferenced (Item);
   begin
      return (if Link.Has_Address then Image (Link.Address) else "");
   end Local_Address;

   -----------------
   -- Name_Server --
   -----------------

   overriding function Name_Server
     (Item  : in out Configuration_Object;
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
     (Item : in out Configuration_Object)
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
      Reschedule;
   end On_Card_Signal;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
   begin
      Timer_Due := Time'Last;
      Link.Tick (Now);
      Check_Test;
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
     (Item : in out Configuration_Object)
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

   -----------------
   -- Renew_Lease --
   -----------------

   overriding procedure Renew_Lease (Item : in out Configuration_Object) is
      pragma Unreferenced (Item);
   begin
      raise Program_Error with "net: no DHCP yet (#299)";
   end Renew_Lease;

   ----------------
   -- Reschedule --
   ----------------

   procedure Reschedule is
      Deadline : constant Time := Link.Next_Deadline;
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
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Configuration_Object) is
      pragma Unreferenced (Item);
   begin

      --  The kernel's tick count starts again at a restore, and the
      --  timers set before it were not saved, so every deadline starts
      --  again too.

      Link.Forget_Neighbours;
      Timer_Due := Time'Last;
      Test := Off;

      --  The card's process was restored as well, and keeps the signal
      --  cap, but giving it again costs nothing.

      if Has_Card then
         Card.Notify (Card_Signal);
      end if;
   end Restored;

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

   ----------------
   -- Set_Static --
   ----------------

   overriding procedure Set_Static
     (Item          : in out Configuration_Object;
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
      The_Configuration.Set_Static ("10.0.2.15", 24, "10.0.2.2");
      Put_Line ("net test: address " & The_Configuration.Local_Address
                & " via " & The_Configuration.Gateway & ": ok");
      Test := Waiting;
      Link.Probe (Now, Link.Gateway);
      Reschedule;
   end Start_Test;

   ----------------
   -- Status_Cap --
   ----------------

   overriding function Status_Cap
     (Item : in out Configuration_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Network.Configuration.Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Network.Configuration.Status_Interface));

   --------------
   -- Use_Dhcp --
   --------------

   overriding procedure Use_Dhcp (Item : in out Configuration_Object) is
      pragma Unreferenced (Item);
   begin
      raise Program_Error with "net: no DHCP yet (#299)";
   end Use_Dhcp;

end Net.Server;
