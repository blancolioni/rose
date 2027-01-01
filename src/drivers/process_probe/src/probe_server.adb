with System;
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
with Rose.Threads;
with Rose.Words;

with Rose.Interfaces.Common.Named.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Interrupt_Probe.Server;

package body Probe_Server is

   use type Rose.Capabilities.Capability;
   use type System.Storage_Elements.Integer_Address;
   use type System.Storage_Elements.Storage_Element;
   use type System.Storage_Elements.Storage_Offset;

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
   --  page, so that it is on one page.

   Wide_Buffer : System.Storage_Elements.Storage_Array (0 .. 18 * 4096 - 1)
     with Alignment => 4096;
   Name_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  The buffer that Call_Pending_Named's Name call receives its text
   --  in. The generated client's first call is Name itself, which needs
   --  an invocation buffer, now that it binds rather than asking the
   --  server for its caps (#2206).
   --  The buffer of eighteen pages that Call_Server_At lends a slice of:
   --  more than a buffer can have (Rose.Limits.Max_Buffer_Pages, #1910).

   Slice_Offset  : System.Storage_Elements.Storage_Offset := 0;
   Slice_Length  : System.Storage_Elements.Storage_Offset := 0;
   Slice_Pending : Boolean := False;
   --  The slice of Wide_Buffer that Call_Server_At lends, and whether
   --  the pending call lends it rather than Buffer.

   function Wide_Fill
     (Index : System.Storage_Elements.Storage_Offset)
      return System.Storage_Elements.Storage_Element
   is (System.Storage_Elements.Storage_Element (Index mod 251));
   --  What Wide_Buffer (Index) starts as.

   Pending_Server : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The server that Call_Server asked the probe to call, once it has
   --  replied.

   Pending_Crowd : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The server that Crowd_Server asked the probe to call, once it has
   --  replied.

   Crowd_Errors : Rose.Words.Word_32 := 0;
   --  What Crowd_Server's lending calls returned (Crowd_State).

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

   Pending_Count : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The server that Count asked the probe to call once it has replied,
   --  before it counts.

   procedure On_Terminate;
   --  The handler of Terminate.

   procedure On_Interrupt;
   --  The handler of Interrupt.

   procedure On_Stop;
   --  The handler of Stop, which Handle_Stop sets.

   procedure On_Pause_Restored;
   --  The Restored handler, which Pausable_Call sets: it adds one to the
   --  region's third word.

   procedure On_Pause_Stop;
   --  The handler of Stop, which Pausable_Call sets: it adds one to the
   --  region's second word.

   Pending_Pausable : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The server that Pausable_Call asked the probe to call, once it has
   --  replied.

   procedure Make_Pausable_Call;
   --  Call Pending_Pausable as Pausable_Call says.

   procedure Call_Pending_Server;
   --  Call Pending_Server with Buffer, wait for the reply, and record
   --  what the call returned.

   function Call_With_Buffer
     (Server : Rose.Capabilities.Capability)
      return Rose.Words.Word_32;
   --  Call Server lending the slice of Wide_Buffer if Slice_Pending, and
   --  Buffer if not, wait for the reply, and return its error as its
   --  position in Invocation_Error, 0 if it succeeded.

   procedure Crowd_Pending_Server;
   --  Call Pending_Crowd as Crowd_Server says, and record what the
   --  lending calls returned.

   procedure Count_Forever;
   --  Call Pending_Count as Call_Server does, and then count in the
   --  first word of the region that Count mapped, until the probe is
   --  destroyed.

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

   overriding procedure Call_Server_At
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_32;
      Length : Rose.Words.Word_32);

   overriding function Slice_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32;

   overriding procedure Crowd_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_32;
      Length : Rose.Words.Word_32);

   overriding function Crowd_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Crowd_Errors);

   overriding procedure Map_Region
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability);

   overriding procedure Count
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability;
      Server : Rose.Capabilities.Capability);

   overriding procedure Handle_Stop
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability);

   overriding procedure Pausable_Call
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability;
      Server : Rose.Capabilities.Capability);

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
      Client       : Rose.Interfaces.Common.Named.Client.Named_Client;
      Saved_Buffer : constant System.Address :=
                       Rose.System_Calls.Buffer_Address;
      Saved_Length : constant System.Storage_Elements.Storage_Count :=
                       Rose.System_Calls.Buffer_Length;
   begin
      Client.Open (Pending_Named);
      Rose.System_Calls.Use_Buffer (Name_Buffer'Address, Name_Buffer'Length);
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
      Rose.System_Calls.Use_Buffer (Saved_Buffer, Saved_Length);

      Rose.System_Calls.Delete_Cap (Pending_Named);
      Pending_Named := Rose.Capabilities.Null_Capability;
   end Call_Pending_Named;

   -------------------------
   -- Call_Pending_Server --
   -------------------------

   procedure Call_Pending_Server is
   begin
      Last_Error := Call_With_Buffer (Pending_Server);
      Slice_Pending := False;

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

   --------------------
   -- Call_Server_At --
   --------------------

   overriding procedure Call_Server_At
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_32;
      Length : Rose.Words.Word_32)
   is
      pragma Unreferenced (Item);
      use type Rose.Words.Word_32;
   begin
      if Offset >= Wide_Buffer'Length
        or else Length = 0
        or else Length > Wide_Buffer'Length - Offset
      then
         Rose.System_Calls.Delete_Cap (Server);
         Last_Error := Client_Failed;
         return;
      end if;

      Slice_Offset := System.Storage_Elements.Storage_Offset (Offset);
      Slice_Length := System.Storage_Elements.Storage_Offset (Length);
      Slice_Pending := True;
      Pending_Server := Server;
   end Call_Server_At;

   ----------------------
   -- Call_With_Buffer --
   ----------------------

   function Call_With_Buffer
     (Server : Rose.Capabilities.Capability)
      return Rose.Words.Word_32
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Server);

      if Slice_Pending then
         for Index in Wide_Buffer'Range loop
            Wide_Buffer (Index) := Wide_Fill (Index);
         end loop;
         Rose.System_Calls.Send_Buffer
           (Params, Slice_Length, Wide_Buffer (Slice_Offset)'Address,
            Writable => True);
      else
         Buffer := (others => Probe_Fill);
         Rose.System_Calls.Send_Buffer
           (Params, Buffer'Length, Buffer'Address, Writable => True);
      end if;

      Rose.System_Calls.Invoke_Capability (Params);

      return (if Params.Control.Flags (Rose.Invocation.Error)
              then Rose.Invocation.Invocation_Error'Pos
                     (Params.Control.Error)
              else 0);
   end Call_With_Buffer;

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

   -----------
   -- Count --
   -----------

   overriding procedure Count
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability;
      Server : Rose.Capabilities.Capability)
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
         First := 0;
      end;
      Pending_Count := Server;
   end Count;

   -------------------
   -- Count_Forever --
   -------------------

   procedure Count_Forever is
      use type Rose.Words.Word_32;
      First : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped;
   begin
      Pending_Server := Pending_Count;
      Pending_Count := Rose.Capabilities.Null_Capability;
      Call_Pending_Server;

      loop
         First := First + 1;
      end loop;
   end Count_Forever;

   --------------------------
   -- Crowd_Pending_Server --
   --------------------------

   procedure Crowd_Pending_Server is
      use type Rose.Words.Word_32;
      Error : Rose.Words.Word_32;
   begin
      Crowd_Errors := 0;
      Slice_Pending := True;

      for Round in 0 .. 1 loop
         Error := Call_With_Buffer (Pending_Crowd);
         Crowd_Errors :=
           Crowd_Errors + (if Round = 0 then Error else Error * 256);

         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Pending_Crowd);
            Rose.System_Calls.Invoke_Capability (Params);
         end;
      end loop;

      Slice_Pending := False;
      Rose.System_Calls.Delete_Cap (Pending_Crowd);
      Pending_Crowd := Rose.Capabilities.Null_Capability;
   end Crowd_Pending_Server;

   ------------------
   -- Crowd_Server --
   ------------------

   overriding procedure Crowd_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_32;
      Length : Rose.Words.Word_32)
   is
      pragma Unreferenced (Item);
      use type Rose.Words.Word_32;
   begin
      if Offset >= Wide_Buffer'Length
        or else Length = 0
        or else Length > Wide_Buffer'Length - Offset
      then
         Rose.System_Calls.Delete_Cap (Server);
         Crowd_Errors := Client_Failed;
         return;
      end if;

      Slice_Offset := System.Storage_Elements.Storage_Offset (Offset);
      Slice_Length := System.Storage_Elements.Storage_Offset (Length);
      Pending_Crowd := Server;
   end Crowd_Server;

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

   -----------------
   -- Handle_Stop --
   -----------------

   overriding procedure Handle_Stop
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
         First := 0;
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Stop_Signal, On_Stop'Access);
         if not Rose.System_Calls.Handle_Named_Signal
           (Rose.Signals.Stop_Signal)
         then
            First := 16#FF#;
         end if;
      end;
   end Handle_Stop;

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

   ------------------------
   -- Make_Pausable_Call --
   ------------------------

   procedure Make_Pausable_Call is
      use type Rose.Words.Word;
      use type Rose.Words.Word_32;
      First  : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped;
      Params : Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Pending_Pausable);
      Pending_Pausable := Rose.Capabilities.Null_Capability;
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(16#2482#));
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.Threads.Pausable_Call (Params);

      First :=
        (if Params.Control.Flags (Rose.Invocation.Error)
         then 16#E000#
           + Rose.Invocation.Invocation_Error'Pos (Params.Control.Error)
         else Rose.Words.Word_32 (Params.Data (0) and 16#FFFF_FFFF#));
   end Make_Pausable_Call;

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

   -----------------------
   -- On_Pause_Restored --
   -----------------------

   procedure On_Pause_Restored is
      use System.Storage_Elements;
      use type Rose.Words.Word_32;
      Third : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped + 8;
   begin
      Third := Third + 1;
   end On_Pause_Restored;

   -------------------
   -- On_Pause_Stop --
   -------------------

   procedure On_Pause_Stop is
      use System.Storage_Elements;
      use type Rose.Words.Word_32;
      Second : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped + 4;
   begin
      Second := Second + 1;
   end On_Pause_Stop;

   -------------

   procedure On_Stop is
      First : Rose.Words.Word_32
        with Import, Volatile, Address => Mapped;
   begin
      First := 1;
      First := (if Rose.System_Calls.Suspend_Self then 2 else 3);
   end On_Stop;

   ------------------
   -- On_Terminate --
   ------------------

   procedure On_Terminate is
   begin
      Terminating := True;
   end On_Terminate;

   -------------------
   -- Pausable_Call --
   -------------------

   overriding procedure Pausable_Call
     (Item   : in out Probe_Object;
      Region : Rose.Capabilities.Capability;
      Server : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
      use System.Storage_Elements;
      Shared : Rose.Interfaces.Storage.Region_Access
        .Region_Access_Object'Class :=
          Rose.Interfaces.Storage.Region_Access.Client.From_Cap (Region);
   begin
      Mapped := Rose.Shared_Regions.Map (Shared);
      declare
         First  : Rose.Words.Word_32
           with Import, Volatile, Address => Mapped;
         Second : Rose.Words.Word_32
           with Import, Volatile, Address => Mapped + 4;
         Third  : Rose.Words.Word_32
           with Import, Volatile, Address => Mapped + 8;
      begin
         First := 0;
         Second := 0;
         Third := 0;
      end;
      Rose.Server.Set_Signal_Handler
        (Context, Rose.Signals.Stop_Signal, On_Pause_Stop'Access);
      Rose.Threads.Set_Restored_Handler (On_Pause_Restored'Access);
      Rose.Threads.Handle_Restored;
      Pending_Pausable := Server;
   end Pausable_Call;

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

   -----------------
   -- Slice_State --
   -----------------

   overriding function Slice_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
      use System.Storage_Elements;
   begin
      for Index in Wide_Buffer'Range loop
         if Wide_Buffer (Index)
           /= (if Index in Slice_Offset .. Slice_Offset + Slice_Length - 1
               then Reply_Fill
               else Wide_Fill (Index))
         then
            return 0;
         end if;
      end loop;
      return 1;
   end Slice_State;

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

         if Pending_Crowd /= Rose.Capabilities.Null_Capability then
            Crowd_Pending_Server;
         end if;

         if Pending_Compute /= Rose.Capabilities.Null_Capability then
            Compute_Until_Interrupt;
         end if;

         if Pending_Count /= Rose.Capabilities.Null_Capability then
            Count_Forever;
         end if;

         if Pending_Pausable /= Rose.Capabilities.Null_Capability then
            Make_Pausable_Call;
         end if;

         exit when Done;
      end loop;
   end Start_Server;

end Probe_Server;
