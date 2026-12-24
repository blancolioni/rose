with Rose.Console_IO;
with Rose.Invocation;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Caps.Cap.Server;
with Rose.Interfaces.Time.Timeout.Server;
with Rose.Interfaces.Time.Timer.Server;

with Rose.Server;
with Rose.System_Calls.Client;
with Rose.System_Calls.Server;

package body Timer.Server is

   type Ticks_Type is new Rose.Words.Word_64;

   --  Each entry holds two caps of the timer's own: Cap, the caller's,
   --  which is invoked when the timer fires, and should be a signal cap
   --  (ADR 0006, section 7; #1073), and Control_Cap, the cap
   --  that Set_Timer returned a copy of, for destroying it.  Both are
   --  deleted when the timer fires or is destroyed, so that a caller
   --  that waits again and again, as restore-install does while it reads
   --  the keyboard (#836), doesn't fill the timer's cap table.

   type Timeout_Entry is
      record
         Id          : Rose.Objects.Capability_Identifier;
         Timeout     : Ticks_Type;
         Cap         : Rose.Capabilities.Capability;
         Control_Cap : Rose.Capabilities.Capability;
      end record;

   procedure Delete_Caps (Item : Timeout_Entry);
   --  Delete the caps that Item holds.

   Max_Timer_Count : constant := 100;
   type Timer_Count is range 0 .. Max_Timer_Count;
   --  Set_Timer refuses a timer when the queue is full, so the count
   --  never passes Max_Timer_Count. Nothing else stops it: checks are
   --  off, and it is one signed byte, so at 128 it would read as -128,
   --  the queue would look empty, and no timer would fire again (#2093).
   subtype Timer_Index is Timer_Count range 1 .. Timer_Count'Last;

   Reserved_Identifier : constant Rose.Objects.Capability_Identifier := 1;
   --  The identifier of checkpoint's Set_Timer cap, which init copies
   --  for it (boot.yaml). Only a call through it may take the queue's
   --  last place. Checkpoint holds one timer at most, and destroys it
   --  before it asks for the next, so that place is always free for it,
   --  and a queue that other callers fill never stops checkpoints
   --  (#2108).

   Queue       : array (Timer_Index) of Timeout_Entry;
   Queue_Front  : Timer_Count := 0;
   Server      : Rose.Server.Server_Context;
   Timeout_Cap : Rose.Capabilities.Capability;
   Next_Cap_Id : Rose.Objects.Capability_Identifier := 1;

   function Next_Id return Rose.Objects.Capability_Identifier;

   procedure On_Timeout (Id : Rose.Objects.Capability_Identifier);
   function Set_Timer
     (Id           : Rose.Objects.Capability_Identifier;
      Milliseconds : Rose.Words.Word;
      Cap          : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;

   procedure Destroy_Timer (Id : Rose.Objects.Capability_Identifier);
   function Get_Timer_Object_Id (Id : Rose.Objects.Capability_Identifier)
     return Rose.Objects.Object_Id;

   procedure Set_Timer (Ticks : Ticks_Type);

   procedure Update_Timer_Queue;

   function Current_Ticks return Ticks_Type;
   function To_Ticks (Milliseconds : Rose.Words.Word)
                      return Ticks_Type
   is (Ticks_Type (Rose.Words."/" (Milliseconds, 10)));

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      function Get_Cap (Index : Positive) return Rose.Capabilities.Capability
      is (Rose.System_Calls.Client.Get_Capability
          (Get_Cap_From_Set, (1 => Rose.Words.Word (Index))));
   begin

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      Console_Cap := Get_Cap (1);
      Rose.Console_IO.Open (Console_Cap);
      Rose.Console_IO.Put_Line ("timer: creating server");

      Set_Timeout_Cap := Get_Cap (2);
      Get_Current_Ticks_Cap := Get_Cap (3);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Timeout_Cap :=
        Rose.System_Calls.Server.Create_Endpoint
          (Create_Endpoint_Cap,
           Rose.Interfaces.Time.Timeout.On_Timeout_Endpoint);

      Rose.Interfaces.Time.Timer.Server.Create_Server
        (Server, Set_Timer'Access);
      Rose.Interfaces.Time.Timeout.Server.Attach_Interface
        (Server, On_Timeout'Access, Instanced => True);
      Rose.Interfaces.Caps.Cap.Server.Attach_Interface
        (Server, Destroy_Timer'Access, Get_Timer_Object_Id'Access,
         Instanced => True);
   end Create_Server;

   -------------------
   -- Current_Ticks --
   -------------------

   function Current_Ticks return Ticks_Type is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Get_Current_Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      return Ticks_Type (Params.Data (0))
        + Ticks_Type (Params.Data (1)) * 2 ** 32;
   end Current_Ticks;

   -----------------
   -- Delete_Caps --
   -----------------

   procedure Delete_Caps (Item : Timeout_Entry) is
   begin
      Rose.System_Calls.Delete_Cap (Item.Cap);
      Rose.System_Calls.Delete_Cap (Item.Control_Cap);
   end Delete_Caps;

   -------------------
   -- Destroy_Timer --
   -------------------

   procedure Destroy_Timer (Id : Rose.Objects.Capability_Identifier) is
      use type Rose.Objects.Capability_Identifier;
      Found : Boolean := False;
   begin
      for Index in 1 .. Queue_Front loop
         if Queue (Index).Id = Id then
            Delete_Caps (Queue (Index));
            Found := True;
         elsif Found then
            Queue (Index - 1) := Queue (Index);
         end if;
      end loop;

      if Found then
         Queue_Front := Queue_Front - 1;
      end if;

   end Destroy_Timer;

   -------------------------
   -- Get_Timer_Object_Id --
   -------------------------

   function Get_Timer_Object_Id
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Object_Id
   is
      pragma Unreferenced (Id);
   begin
      return 0;
   end Get_Timer_Object_Id;

   -------------
   -- Next_Id --
   -------------

   function Next_Id return Rose.Objects.Capability_Identifier is
      use type Rose.Objects.Capability_Identifier;
   begin
      return Id : constant Rose.Objects.Capability_Identifier := Next_Cap_Id
      do
         Next_Cap_Id := Next_Cap_Id + 1;
      end return;
   end Next_Id;

   ----------------
   -- On_Timeout --
   ----------------

   procedure On_Timeout (Id : Rose.Objects.Capability_Identifier) is
      pragma Unreferenced (Id);
      Now : constant Ticks_Type := Current_Ticks;
   begin

      --  The kernel's timeout says only that it is time to look at the
      --  queue. It may be stale, if an earlier timer was set or the
      --  front one destroyed after it was set, and it may stand for
      --  more than one, since the kernel keeps one queued timeout in
      --  place of two (#1014). So every timer that is due fires, and
      --  no other.

      while Queue_Front > 0
        and then Queue (Queue_Front).Timeout <= Now
      loop
         declare
            Params  : aliased Rose.Invocation.Invocation_Record;
            Timeout : constant Timeout_Entry := Queue (Queue_Front);
         begin
            --  A signal cap never waits, and its bit is kept until the
            --  caller next receives, so the expiry isn't lost. Any
            --  other cap is sent to without waiting, and without a
            --  reply cap, which nothing would wait on (#213): if its
            --  receiver isn't receiving, the expiry is lost, and giving
            --  the right cap is the caller's business (#1073).

            Rose.System_Calls.Initialize_Send (Params, Timeout.Cap);
            Params.Control.Flags (Rose.Invocation.Block) := False;
            Params.Control.Flags (Rose.Invocation.Create_Reply_Cap) := False;
            Rose.System_Calls.Invoke_Capability (Params);
            Delete_Caps (Timeout);
            Queue_Front := Queue_Front - 1;
         end;
      end loop;

      Update_Timer_Queue;
   end On_Timeout;

   ---------------
   -- Set_Timer --
   ---------------

   function Set_Timer
     (Id           : Rose.Objects.Capability_Identifier;
      Milliseconds : Rose.Words.Word;
      Cap          : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Objects.Capability_Identifier;
      Limit : constant Timer_Count :=
                (if Id = Reserved_Identifier
                 then Max_Timer_Count
                 else Max_Timer_Count - 1);
   begin

      --  A full queue refuses the timer: the caller's cap is deleted,
      --  and the call fails (#2093). This comes before the control cap
      --  is made, so a refused call leaves nothing behind. The last
      --  place is kept for checkpoint (#2108).

      if Queue_Front >= Limit then
         Rose.System_Calls.Delete_Cap (Cap);
         Rose.Server.Fail (Rose.Invocation.Out_Of_Capabilities);
         return Rose.Capabilities.Null_Capability;
      end if;

      declare
         New_Id    : constant Rose.Objects.Capability_Identifier :=
                       Next_Id;
         New_Entry : constant Timeout_Entry :=
                       Timeout_Entry'
                         (Id          => New_Id,
                          Timeout     =>
                            To_Ticks (Milliseconds) + Current_Ticks,
                          Cap         => Cap,
                          Control_Cap =>
                            Rose.System_Calls.Server.Create_Endpoint
                              (Create_Cap  => Create_Endpoint_Cap,
                               Endpoint_Id => Rose.Interfaces.Caps.Cap
                                 .Cap_Interface,
                               Identifier  => New_Id));
         Index     : Timer_Count := Queue_Front;
         Reset     : constant Boolean :=
                       (Queue_Front = 0
                        or else New_Entry.Timeout
                        < Queue (Queue_Front).Timeout);
      begin
         while Index > 0
           and then Queue (Index).Timeout < New_Entry.Timeout
         loop
            Queue (Index + 1) := Queue (Index);
            Index := Index - 1;
         end loop;
         Queue (Index + 1) := New_Entry;
         Queue_Front := Queue_Front + 1;

         if Reset then
            Update_Timer_Queue;
         end if;

         return New_Entry.Control_Cap;
      end;
   end Set_Timer;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer (Ticks : Ticks_Type) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Set_Timeout_Cap);
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word (Ticks));
      Rose.System_Calls.Send_Cap
        (Params, Timeout_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Set_Timer;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Server);
   end Start_Server;

   ------------------------
   -- Update_Timer_Queue --
   ------------------------

   procedure Update_Timer_Queue is
   begin
      if Queue_Front > 0 then
         declare
            Ticks : constant Ticks_Type :=
                      Queue (Queue_Front).Timeout;
            Current : constant Ticks_Type := Current_Ticks;
         begin

            --  The kernel never fires a timeout of 0 ticks, so a timer
            --  that is due already fires on the next tick.

            Set_Timer
              (if Ticks <= Current then 1 else Ticks - Current);
         end;
      end if;
   end Update_Timer_Queue;

end Timer.Server;
