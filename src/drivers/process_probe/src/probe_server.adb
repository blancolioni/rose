with System.Storage_Elements;

with Rose.Shared_Regions;
with Rose.Interfaces.Processes.Process.Client;
with Rose.Interfaces.Processes.Segment;
with Rose.Interfaces.Storage.Region_Access.Client;

with Rose.Capabilities.Standard;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Server;
with Rose.Signals;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Common.Named.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Interrupt_Probe.Server;

package body Probe_Server is

   use type Rose.Capabilities.Capability;
   use type System.Storage_Elements.Integer_Address;
   use type System.Storage_Elements.Storage_Element;

   --  The object and the context are the package's, at library level, as
   --  the server keeps access values to them.

   Context : Rose.Server.Server_Context;

   Handling    : Boolean := False;
   --  The probe has registered its Terminate handler.

   Terminating : Boolean := False;
   --  The handler has run.

   Done        : Boolean := False;
   --  The probe has said that it is terminating, and stops serving.

   Probe_Fill : constant := 16#50#;
   Reply_Fill : constant := 16#AA#;

   Buffer : System.Storage_Elements.Storage_Array (1 .. 256) :=
              (others => Probe_Fill)
     with Alignment => 4096;
   --  The buffer that the probe lends the server it calls. It starts a
   --  page, as the kernel gives the server the address of the buffer's
   --  first page, not of the buffer within it.

   Pending_Server : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The server that Call_Server asked the probe to call, once it has
   --  replied.

   Pending_Named : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The server that Call_Named asked the probe to call through a
   --  client, once it has replied.

   Client_Interrupted : constant := 16#100#;
   Client_Failed      : constant := 16#101#;
   --  Outcome after Call_Named, when the client raised Interrupted or
   --  Invocation_Error.

   Handling_Interrupt : Boolean := False;
   --  The probe has registered its Interrupt handler.

   Pending_Compute : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
   --  The server that Compute asked the probe to call once it has taken
   --  an Interrupt, once it has replied.

   Compute_Limit : constant := 10_000_000;
   --  How many times Compute asks for an Interrupt before it gives up.

   Took_Bits : Rose.Words.Word_32 := 0;
   --  What Compute saw (Took).

   Last_Error : Rose.Words.Word_32 := 0;
   --  What the last call to a server returned (Outcome).

   Interrupts : Rose.Words.Word_32 := 0;
   --  How many times the Interrupt handler has run.

   Region_Marker : constant := 16#1297_0001#;
   --  What Map_Region writes into the region's first word.

   Mapped : System.Address := System.Null_Address;
   --  Where Map_Region mapped its region.

   procedure On_Terminate;
   --  The handler of Terminate.

   procedure On_Interrupt;
   --  The handler of Interrupt.

   procedure Call_Pending_Server;
   --  Call Pending_Server with Buffer, wait for the reply, and record
   --  what the call returned.

   procedure Call_Pending_Named;
   --  Ask Pending_Named's Name through a generated client, and record
   --  what the client raised.

   procedure Handle_Interrupt;
   --  Start to handle Interrupt, unless the probe does already.

   procedure Compute_Until_Interrupt;
   --  Ask for an Interrupt until one comes, then call Pending_Compute,
   --  and ask once more.

   type Probe_Object is
     limited new Rose.Interfaces.Processes.Interrupt_Probe.Server
       .Interrupt_Probe_Interface
   with null record;

   overriding function Interrupt_Probe_Cap
     (Item : in out Probe_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Interrupt_Probe.Server.Cap_Of
         (Context, Item));

   overriding function Named_Cap
     (Item : in out Probe_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Interrupt_Probe.Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Interrupt_Probe.Named_Interface));

   overriding function Name (Item : in out Probe_Object) return String;

   overriding procedure Call_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Handle : Boolean);

   overriding function Outcome
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Last_Error);

   overriding function Buffer_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32;

   overriding function Interrupt_Count
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Interrupts);

   overriding procedure Call_Named
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability);

   overriding procedure Compute
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability);

   overriding function Took
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Took_Bits);

   overriding function Ignore
     (Item   : in out Probe_Object;
      Signal : Rose.Words.Word_32)
      return Rose.Words.Word_32;

   overriding procedure Map_Region
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability);

   overriding function Read_Region
     (Item : in out Probe_Object)
      return Rose.Words.Word_32;

   overriding function Remap_Region
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability)
      return Rose.Words.Word_32;

   Probe : aliased Probe_Object;

   ------------------
   -- Buffer_State --
   ------------------

   overriding function Buffer_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
   begin
      if (for all Byte of Buffer => Byte = Probe_Fill) then
         return 0;
      elsif (for all Byte of Buffer => Byte = Reply_Fill) then
         return 1;
      else
         return 2;
      end if;
   end Buffer_State;

   ----------------
   -- Call_Named --
   ----------------

   overriding procedure Call_Named
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      Handle_Interrupt;
      Pending_Named := Server;
   end Call_Named;

   ------------------------
   -- Call_Pending_Named --
   ------------------------

   procedure Call_Pending_Named is
      Client : Rose.Interfaces.Common.Named.Client.Named_Client;
   begin
      Client.Open (Pending_Named);
      begin
         declare
            Name : constant String := Client.Name;
            pragma Unreferenced (Name);
         begin
            Last_Error := 0;
         end;
      exception
         when Rose.Interfaces.Objects.Interrupted =>
            Last_Error := Client_Interrupted;
         when Rose.Interfaces.Objects.Invocation_Error =>
            Last_Error := Client_Failed;
      end;

      Rose.System_Calls.Delete_Cap (Pending_Named);
      Pending_Named := Rose.Capabilities.Null_Capability;
   end Call_Pending_Named;

   -------------------------
   -- Call_Pending_Server --
   -------------------------

   procedure Call_Pending_Server is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Buffer := (others => Probe_Fill);
      Rose.System_Calls.Initialize_Send (Params, Pending_Server);
      Rose.System_Calls.Send_Buffer
        (Params, Buffer'Length, Buffer'Address, Writable => True);
      Rose.System_Calls.Invoke_Capability (Params);

      Last_Error :=
        (if Params.Control.Flags (Rose.Invocation.Error)
         then Rose.Invocation.Invocation_Error'Pos (Params.Control.Error)
         else 0);

      Rose.System_Calls.Delete_Cap (Pending_Server);
      Pending_Server := Rose.Capabilities.Null_Capability;
   end Call_Pending_Server;

   -----------------
   -- Call_Server --
   -----------------

   overriding procedure Call_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Handle : Boolean)
   is
      pragma Unreferenced (Item);
   begin
      if Handle then
         Handle_Interrupt;
      end if;

      Pending_Server := Server;
   end Call_Server;

   -------------
   -- Compute --
   -------------

   overriding procedure Compute
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      Handle_Interrupt;
      Pending_Compute := Server;
   end Compute;

   -----------------------------
   -- Compute_Until_Interrupt --
   -----------------------------

   procedure Compute_Until_Interrupt is
      use type Rose.Words.Word_32;
   begin
      Took_Bits := 0;

      for I in 1 .. Compute_Limit loop
         if Rose.System_Calls.Take_Interrupt then
            Took_Bits := 1;
            exit;
         end if;
      end loop;

      --  The Interrupt is taken, so this call isn't refused.

      Pending_Server := Pending_Compute;
      Pending_Compute := Rose.Capabilities.Null_Capability;
      Call_Pending_Server;

      if Rose.System_Calls.Take_Interrupt then
         Took_Bits := Took_Bits or 2;
      end if;
   end Compute_Until_Interrupt;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   procedure Handle_Interrupt is
   begin
      if not Handling_Interrupt then
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Interrupt_Signal, On_Interrupt'Access);
         Handling_Interrupt := True;
      end if;
   end Handle_Interrupt;

   ------------
   -- Ignore --
   ------------

   overriding function Ignore
     (Item   : in out Probe_Object;
      Signal : Rose.Words.Word_32)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
      use type Rose.Words.Word_32;
   begin
      return (if Signal <= 7
                and then Rose.System_Calls.Ignore_Named_Signal
                           (Natural (Signal))
              then 1 else 0);
   end Ignore;

   ----------------
   -- Map_Region --
   ----------------

   overriding procedure Map_Region
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
      Shared : Rose.Interfaces.Storage.Region_Access
        .Region_Access_Object'Class :=
          Rose.Interfaces.Storage.Region_Access.Client.From_Cap (Region);
   begin
      Mapped := Rose.Shared_Regions.Map (Shared);
      declare
         First : Rose.Words.Word_32
           with Import, Volatile, Address => Mapped;
      begin
         First := Region_Marker;
      end;
   end Map_Region;

   ----------
   -- Name --
   ----------

   overriding function Name (Item : in out Probe_Object) return String is
      pragma Unreferenced (Item);
   begin
      if Terminating then
         Done := True;
         return "terminating";
      end if;

      if not Handling then
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Terminate_Signal, On_Terminate'Access);
         Handling := True;
      end if;

      return "probe";
   end Name;

   ------------------
   -- On_Interrupt --
   ------------------

   procedure On_Interrupt is
      use type Rose.Words.Word_32;
   begin
      Interrupts := Interrupts + 1;
   end On_Interrupt;

   ------------------
   -- On_Terminate --
   ------------------

   procedure On_Terminate is
   begin
      Terminating := True;
   end On_Terminate;

   -----------------
   -- Read_Region --
   -----------------

   overriding function Read_Region
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
      First : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped;
   begin
      return First;
   end Read_Region;

   ------------------
   -- Remap_Region --
   ------------------

   overriding function Remap_Region
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
      use Rose.Interfaces.Processes.Segment;
      use type Rose.Words.Word;
      Page   : constant Rose.Words.Word :=
                 Rose.Words.Word
                   (System.Storage_Elements.To_Integer (Mapped) / 4096);
      Shared : Rose.Interfaces.Storage.Region_Access
        .Region_Access_Object'Class :=
          Rose.Interfaces.Storage.Region_Access.Client.From_Cap (Region);
      Self   : Rose.Interfaces.Processes.Process.Client.Process_Client;
   begin
      Rose.Interfaces.Processes.Process.Client.Open
        (Self, Rose.Capabilities.Standard.Process_Interface_Cap);
      Self.Add_Segment
        (Virtual_Base  => Page,
         Virtual_Bound => Page + 1,
         Region        => Shared,
         Region_Offset => 0,
         Flags         =>
           Segment_Readable + Segment_Writable + Segment_Shared);
      return 1;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return 0;
   end Remap_Region;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Interfaces.Processes.Interrupt_Probe.Server.Publish
        (Context, Probe'Access);
      loop
         Rose.Server.Receive_Message (Context);

         --  The call is made after Call_Server has replied, so that the
         --  test, which serves it, isn't waiting for the probe.

         if Pending_Server /= Rose.Capabilities.Null_Capability then
            Call_Pending_Server;
         end if;

         if Pending_Named /= Rose.Capabilities.Null_Capability then
            Call_Pending_Named;
         end if;

         if Pending_Compute /= Rose.Capabilities.Null_Capability then
            Compute_Until_Interrupt;
         end if;

         exit when Done;
      end loop;
   end Start_Server;

end Probe_Server;
