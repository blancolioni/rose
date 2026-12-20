with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;

with Tests.Registry;

package body Tests.Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word_32;

   package Probes renames Rose.Interfaces.Processes.Interrupt_Probe.Client;

   Extra_Endpoints : constant := 70;
   --  More than the 64 that a process could register before #1199,
   --  and few enough to leave room for the endpoints that this process
   --  already has and those that later tests make.

   Limit_Endpoint_Base : constant Rose.Objects.Endpoint_Id :=
                           16#1199_0000_0000_0000#;
   --  The endpoints are this process's alone, so any ids will do.

   Offset_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#1649_0000_0000_0001#;

   Slice_Offset : constant := 4096 - 100;
   Slice_Length : constant := 256;
   --  The slice of the probe's two pages that it lends: it starts part
   --  way into the first page and ends in the second.

   Object_Count : constant := 3_000;

   First_Endpoint  : constant Rose.Objects.Endpoint_Id := 16#1001#;
   Second_Endpoint : constant Rose.Objects.Endpoint_Id := 16#1002#;
   Other_Endpoint  : constant Rose.Objects.Endpoint_Id := 16#1003#;

   function Identifier
     (Index : Positive)
      return Rose.Objects.Capability_Identifier
   is (Rose.Objects.Capability_Identifier (Index));

   function Cap
     (Index    : Positive;
      Endpoint : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Capability (Index * 4)
       + (if Endpoint = First_Endpoint then 1 else 2));
   --  A cap that is not null, and that tells the object and the endpoint
   --  it was made for. It is never a real cap: this table is not asked to
   --  delete any.

   -------------------------
   -- Endpoint_Limit_Test --
   -------------------------

   function Endpoint_Limit_Test return Boolean is
      Create      : constant Rose.Capabilities.Capability :=
                      Rose.System_Calls.Create_Endpoint_Capability;
      Last_Entry  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
      Receive_Cap : Rose.Capabilities.Capability;

      function Fail (Message : String) return Boolean;
      --  Report Message, and fail the test.

      function Call_Last return Boolean;
      --  A probe calls Last_Entry, and this process receives the call on
      --  Receive_Cap and answers it.

      ---------------
      -- Call_Last --
      ---------------

      function Call_Last return Boolean is
         Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class
         renames Tests.Registry.Launcher ("process_probe").all;
         Control  : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
         Probe    : Probes.Interrupt_Probe_Client;
         Call     : aliased Rose.Invocation.Invocation_Record;
         Answer   : aliased Rose.Invocation.Invocation_Record;
      begin
         Probe.Open (Control.Published_Interface);
         Probe.Call_Server (Last_Entry, Handle => False);

         Rose.System_Calls.Initialize_Receive (Call, Receive_Cap);
         Rose.System_Calls.Expect_Buffer (Call);
         Rose.System_Calls.Invoke_Capability (Call);

         if Call.Control.Flags (Rose.Invocation.Error)
           or else Call.Reply_Cap = Rose.Capabilities.Null_Capability
         then
            Control.Destroy;
            return Fail ("no call on the last endpoint");
         end if;

         Rose.System_Calls.Initialize_Reply (Answer, Call.Reply_Cap);
         Rose.System_Calls.Invoke_Capability (Answer);

         if Answer.Control.Flags (Rose.Invocation.Error) then
            Control.Destroy;
            return Fail ("the reply failed");
         end if;

         if Probe.Outcome /= 0 then
            Control.Destroy;
            return Fail ("the probe's call returned"
                         & Rose.Words.Word_32'Image (Probe.Outcome));
         end if;

         Control.Destroy;
         return True;
      end Call_Last;

      ----------
      -- Fail --
      ----------

      function Fail (Message : String) return Boolean is
      begin
         Ada.Text_IO.Put (": ");
         Ada.Text_IO.Put (Message);
         return False;
      end Fail;

   begin
      Ada.Text_IO.Put ("Endpoint limit test");

      if Create = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no Create_Endpoint cap)");
         return True;
      end if;

      for Index in 1 .. Extra_Endpoints loop
         if Last_Entry /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Last_Entry);
         end if;

         Last_Entry :=
           Rose.System_Calls.Server.Create_Endpoint
             (Create,
              Limit_Endpoint_Base + Rose.Objects.Endpoint_Id (Index));

         if Last_Entry = Rose.Capabilities.Null_Capability then
            return Fail ("endpoint" & Index'Image & " of"
                         & Natural'Image (Extra_Endpoints) & " refused");
         end if;
      end loop;

      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap
          (Create, Limit_Endpoint_Base + Extra_Endpoints);

      if Receive_Cap = Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Last_Entry);
         return Fail ("no receive cap for the last endpoint");
      end if;

      return Result : constant Boolean := Call_Last do
         Rose.System_Calls.Delete_Cap (Last_Entry);
         Rose.System_Calls.Delete_Cap (Receive_Cap);
      end return;
   end Endpoint_Limit_Test;

   -------------------
   -- Instance_Test --
   -------------------

   function Instance_Test return Boolean is
      Table : Rose.Server.Server_Instance;
      Empty : Rose.Server.Server_Instance;
   begin
      Ada.Text_IO.Put ("Server instance test");

      for Index in 1 .. Object_Count loop
         Rose.Server.Set_Instance_Cap
           (Table, First_Endpoint, Identifier (Index),
            Cap (Index, First_Endpoint));
         Rose.Server.Set_Instance_Cap
           (Table, Second_Endpoint, Identifier (Index),
            Cap (Index, Second_Endpoint));
      end loop;

      for Index in 1 .. Object_Count loop
         if Rose.Server.Get_Instance_Cap
           (Table, First_Endpoint, Identifier (Index))
           /= Cap (Index, First_Endpoint)
           or else Rose.Server.Get_Instance_Cap
             (Table, Second_Endpoint, Identifier (Index))
           /= Cap (Index, Second_Endpoint)
           or else not Rose.Server.Has_Instance
             (Table, First_Endpoint, Identifier (Index))
           or else Rose.Server.Has_Instance
             (Table, Other_Endpoint, Identifier (Index))
         then
            return False;
         end if;
      end loop;

      --  An object nothing was set for has no caps.

      if Rose.Server.Has_Instance
           (Table, First_Endpoint, Identifier (Object_Count + 1))
        or else Rose.Server.Get_Instance_Cap
          (Table, First_Endpoint, Identifier (Object_Count + 1))
        /= Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      --  The first cap set for an endpoint is the one found.

      Rose.Server.Set_Instance_Cap
        (Table, First_Endpoint, Identifier (1), Cap (2, First_Endpoint));
      if Rose.Server.Get_Instance_Cap
        (Table, First_Endpoint, Identifier (1))
        /= Cap (1, First_Endpoint)
      then
         return False;
      end if;

      --  Removing an object takes away its caps and no one else's. The
      --  caps here are null, which Remove_Instance does not delete.

      for Index in 1 .. Object_Count loop
         Rose.Server.Set_Instance_Cap
           (Empty, First_Endpoint, Identifier (Index),
            Rose.Capabilities.Null_Capability);
      end loop;

      for Index in 1 .. Object_Count loop
         if Index mod 2 = 0 then
            Rose.Server.Remove_Instance (Empty, Identifier (Index));
         end if;
      end loop;

      for Index in 1 .. Object_Count loop
         if Rose.Server.Has_Instance
           (Empty, First_Endpoint, Identifier (Index))
           /= (Index mod 2 = 1)
         then
            return False;
         end if;
      end loop;

      return True;
   end Instance_Test;

   ------------------------
   -- Offset_Buffer_Test --
   ------------------------

   function Offset_Buffer_Test return Boolean is
      use System.Storage_Elements;
      Create      : constant Rose.Capabilities.Capability :=
                      Rose.System_Calls.Create_Endpoint_Capability;
      Entry_Cap   : Rose.Capabilities.Capability;
      Receive_Cap : Rose.Capabilities.Capability;
      Passed      : Boolean := True;

      function Fail (Message : String) return Boolean;
      --  Report Message, and fail the test.

      procedure Serve;
      --  A probe calls Entry_Cap, lending its slice, and this process
      --  receives the call, checks the slice, fills it, and replies.

      ----------
      -- Fail --
      ----------

      function Fail (Message : String) return Boolean is
      begin
         Ada.Text_IO.Put (": ");
         Ada.Text_IO.Put (Message);
         return False;
      end Fail;

      -----------
      -- Serve --
      -----------

      procedure Serve is
         Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class
         renames Tests.Registry.Launcher ("process_probe").all;
         Control  : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
         Probe    : Probes.Interrupt_Probe_Client;
         Call     : aliased Rose.Invocation.Invocation_Record;
         Answer   : aliased Rose.Invocation.Invocation_Record;
      begin
         Probe.Open (Control.Published_Interface);
         Probe.Call_Server_At (Entry_Cap, Slice_Offset, Slice_Length);

         Rose.System_Calls.Initialize_Receive (Call, Receive_Cap);
         Rose.System_Calls.Expect_Buffer (Call);
         Rose.System_Calls.Invoke_Capability (Call);

         if Call.Control.Flags (Rose.Invocation.Error)
           or else Call.Reply_Cap = Rose.Capabilities.Null_Capability
         then
            Control.Destroy;
            Passed := Fail ("no call from the probe");
            return;
         end if;

         if Call.Buffer_Length /= Slice_Length then
            Passed := Fail ("the buffer has the wrong length");
         elsif To_Integer (Call.Buffer_Address) mod 4096
           /= Slice_Offset mod 4096
         then
            Passed := Fail ("the buffer isn't as far into its page as the"
                            & " probe's is");
         else
            declare
               Received : Storage_Array (0 .. Slice_Length - 1)
                 with Import, Address => Call.Buffer_Address;
            begin
               for Index in Received'Range loop
                  if Received (Index)
                    /= Storage_Element ((Slice_Offset + Index) mod 251)
                  then
                     Passed := Fail ("the server doesn't see the probe's"
                                     & " bytes");
                     exit;
                  end if;
               end loop;
               Received := (others => 16#AA#);
            end;
         end if;

         Rose.System_Calls.Initialize_Reply (Answer, Call.Reply_Cap);
         Rose.System_Calls.Invoke_Capability (Answer);

         if not Passed then
            null;
         elsif Answer.Control.Flags (Rose.Invocation.Error) then
            Passed := Fail ("the reply failed");
         elsif Probe.Outcome /= 0 then
            Passed := Fail ("the probe's call returned"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
         elsif Probe.Slice_State /= 1 then
            Passed := Fail ("the server's writes aren't the probe's slice");
         end if;

         Control.Destroy;
      end Serve;

   begin
      Ada.Text_IO.Put ("Offset buffer test");

      if Create = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no Create_Endpoint cap)");
         return True;
      end if;

      Entry_Cap :=
        Rose.System_Calls.Server.Create_Endpoint (Create, Offset_Endpoint);
      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap
          (Create, Offset_Endpoint);

      if Entry_Cap = Rose.Capabilities.Null_Capability
        or else Receive_Cap = Rose.Capabilities.Null_Capability
      then
         if Entry_Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Entry_Cap);
         end if;
         if Receive_Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Receive_Cap);
         end if;
         return Fail ("no endpoint");
      end if;

      Serve;

      Rose.System_Calls.Delete_Cap (Entry_Cap);
      Rose.System_Calls.Delete_Cap (Receive_Cap);
      return Passed;
   end Offset_Buffer_Test;

end Tests.Server;
