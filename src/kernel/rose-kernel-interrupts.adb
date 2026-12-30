with Rose.Capabilities.Layout;
with Rose.Invocation;

with Rose.Arch.PIC;

with Rose.Boot.Console;
with Rose.Kernel.Processes;
with Rose.Kernel.Processes.Checkpoint_Waits;

package body Rose.Kernel.Interrupts is

   use type Rose.Kernel.Processes.Process_Id;

   type Interrupt_Argument_Spec is
     (No_Argument_Handler,
      Word_Argument_Handler,
      CPU_Exception_Handler,
      Capability_Handler);

   type Interrupt_Handler_Record
     (Spec : Interrupt_Argument_Spec := No_Argument_Handler);

   type Interrupt_Handler_Access is
     access all Interrupt_Handler_Record;

   type Interrupt_Handler_Record
     (Spec : Interrupt_Argument_Spec := No_Argument_Handler)
   is
      record
         Next : Interrupt_Handler_Access;
         case Spec is
            when No_Argument_Handler =>
               No_Argument    : Interrupt_Handler;
            when Word_Argument_Handler =>
               Word_Argument  : Interrupt_Word_Handler;
            when CPU_Exception_Handler =>
               Ex             : Exception_Handler;
            when Capability_Handler =>
               Handler_Object : Rose.Objects.Object_Id;
               Handler_Cap    : Rose.Capabilities.Capability;
               Level          : Boolean;
               --  The line is level-triggered, so it is masked until the
               --  handler acknowledges the interrupt (#295).
               Pending        : Boolean := False;
               --  The handler was sent an interrupt on a level-triggered
               --  line, and hasn't acknowledged it. The line stays masked
               --  until no handler on it is pending (#1965).
               Undelivered    : Boolean := False;
               Argument       : Rose.Words.Word := 0;
               --  The handler's process couldn't take its interrupt when
               --  it arrived, so it is sent, with Argument, when the
               --  process next receives. It waits here rather than in the
               --  process's one queued message, where another line's
               --  interrupt would take its place and leave this line
               --  masked for good (#2016). Like a queued interrupt, it
               --  belongs to the boot it arrived in: a restore makes new
               --  handlers, with none.
         end case;
      end record;

   Max_Interrupt_Handlers : constant := 100;

   type Interrupt_Handler_Array is
     array (1 .. Max_Interrupt_Handlers)
     of aliased Interrupt_Handler_Record;

   Interrupt_Handler_Table : Interrupt_Handler_Array;
   Interrupt_Handler_Count : Natural := 0;

   Interrupt_Table        : array (Rose.Arch.Interrupts.Interrupt_Vector)
     of Interrupt_Handler_Access :=
       (others => null);

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Handler_Access);

   function Send_Interrupt
     (Handler  : in out Interrupt_Handler_Record;
      Argument : Rose.Words.Word)
      return Boolean;
   --  Send the interrupt to Handler's process, and return True, or return
   --  False if there is no such process. A process that can't take the
   --  message now gets it when it next receives (#2016).

   procedure Send_Interrupt_Cap
     (Pid      : Rose.Kernel.Processes.Process_Id;
      Cap      : Rose.Capabilities.Capability;
      Argument : Rose.Words.Word);
   --  Send the interrupt to Cap of Pid, which takes it now.

   function Endpoint_Of
     (Handler : Interrupt_Handler_Record)
      return Rose.Objects.Endpoint_Index;
   --  The endpoint, in Handler's process, that its interrupts are sent to.

   function Next_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Natural;
   --  The index in Interrupt_Handler_Table of a handler of Object's whose
   --  interrupt waits for it on Endpoint, or on any endpoint if Endpoint
   --  is 0, or 0 if none does. The search starts after Last_Delivered, so
   --  that a line that interrupts often can't keep another waiting.

   Last_Delivered : Natural := 0;
   --  The handler whose waiting interrupt was sent last (#2016).

   function Is_Live (Object : Rose.Objects.Object_Id) return Boolean
   is (Rose.Kernel.Processes.To_Process_Id (Object)
       /= Rose.Kernel.Processes.Null_Process_Id);
   --  A handler's process can exit without its handler being removed, so
   --  only a live handler can hold a line masked (#1965).

   -----------------
   -- Acknowledge --
   -----------------

   function Acknowledge
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Object    : Rose.Objects.Object_Id)
      return Boolean
   is
      use type Rose.Objects.Object_Id;
      It      : Interrupt_Handler_Access := Interrupt_Table (Interrupt);
      Cleared : Boolean := False;
      Waiting : Boolean := False;
   begin
      while It /= null loop
         if It.Spec = Capability_Handler and then It.Pending then
            if not Cleared and then It.Handler_Object = Object then
               It.Pending := False;
               Cleared := True;
            elsif Is_Live (It.Handler_Object) then
               Waiting := True;
            end if;
         end if;
         It := It.Next;
      end loop;
      return not Waiting;
   end Acknowledge;

   ---------------------
   -- Can_Add_Handler --
   ---------------------

   function Can_Add_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector)
      return Boolean
   is
      It : Interrupt_Handler_Access := Interrupt_Table (Interrupt);
   begin
      if It = null then
         return True;
      elsif Interrupt not in 32 .. 47
        or else not Rose.Arch.PIC.Is_Level_Triggered
          (Rose.Words.Word_8 (Natural (Interrupt) - 32))
      then
         return False;
      end if;

      while It /= null loop
         if It.Spec /= Capability_Handler then
            return False;
         end if;
         It := It.Next;
      end loop;

      return True;
   end Can_Add_Handler;

   -----------------
   -- Endpoint_Of --
   -----------------

   function Endpoint_Of
     (Handler : Interrupt_Handler_Record)
      return Rose.Objects.Endpoint_Index
   is
      Layout : Rose.Capabilities.Layout.Capability_Layout;
   begin
      Rose.Kernel.Processes.Get_Cap
        (Rose.Kernel.Processes.To_Process_Id (Handler.Handler_Object),
         Handler.Handler_Cap, Layout);
      return Layout.Header.Endpoint;
   end Endpoint_Of;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   function Handle_Interrupt
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Argument  : Rose.Words.Word)
      return Interrupt_Handler_Status
   is
      It        : Interrupt_Handler_Access := Interrupt_Table (Interrupt);
      State     : Interrupt_Handler_Status := Finished;
      New_State : Interrupt_Handler_Status;
   begin

      if It = null then
         Rose.Boot.Console.Put ("kernel: ");
         Rose.Boot.Console.Put (Rose.Words.Word_8 (Interrupt));
         Rose.Boot.Console.Put (" ");
         Rose.Boot.Console.Put (Argument);
         Rose.Boot.Console.Put (": no handler                       ");
         Rose.Boot.Console.New_Line;
      end if;

      while It /= null loop
         case It.Spec is
            when No_Argument_Handler =>
               New_State := It.No_Argument.all;
            when Word_Argument_Handler =>
               New_State := It.Word_Argument (Argument);
            when CPU_Exception_Handler =>
               It.Ex.all;
               New_State := Finished;
            when Capability_Handler =>

               --  A level-triggered line stays asserted until the driver
               --  has dealt with its device, which it can't do before the
               --  EOI that follows. So the line is masked, and the driver
               --  unmasks it with its acknowledge cap (#295). PCI lines
               --  are shared, so every driver on the line is sent the
               --  interrupt, and the line is unmasked when the last of
               --  them has acknowledged it (#1965).

               if It.Level then
                  Rose.Arch.PIC.Disable_IRQ
                    (Rose.Words.Word_8 (Natural (Interrupt) - 32));
               end if;
               if Send_Interrupt (It.all, Argument) then
                  It.Pending := It.Level;
               end if;
               --  The handler process is now ready; reschedule so that
               --  it runs now rather than at the next clock tick (#212).
               Rose.Kernel.Processes.Set_Current_State
                 (Rose.Kernel.Processes.Current_Process_Id,
                  Rose.Kernel.Processes.Ready);
               New_State := Not_Finished;
         end case;
         if New_State = Not_Finished then
            State := New_State;
         end if;
         It := It.Next;
      end loop;
      return State;
   end Handle_Interrupt;

   -----------------
   -- Has_Handler --
   -----------------

   function Has_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector)
      return Boolean
   is
   begin
      return Interrupt_Table (Interrupt) /= null;
   end Has_Handler;

   ---------------------
   -- Has_Undelivered --
   ---------------------

   function Has_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean
   is
   begin
      return Next_Undelivered (Object, Endpoint) /= 0;
   end Has_Undelivered;

   --------------------------
   -- Iterate_Cap_Handlers --
   --------------------------

   procedure Iterate_Cap_Handlers
     (Process : not null access procedure
        (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
         Object    : Rose.Objects.Object_Id;
         Cap       : Rose.Capabilities.Capability))
   is
   begin
      for Interrupt in Interrupt_Table'Range loop
         declare
            It : Interrupt_Handler_Access := Interrupt_Table (Interrupt);
         begin
            while It /= null loop
               if It.Spec = Capability_Handler then
                  Process (Interrupt, It.Handler_Object, It.Handler_Cap);
               end if;
               It := It.Next;
            end loop;
         end;
      end loop;
   end Iterate_Cap_Handlers;

   -----------------------
   -- Move_Cap_Handlers --
   -----------------------

   procedure Move_Cap_Handlers
     (Object : Rose.Objects.Object_Id;
      Move   : not null access function
        (Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability)
   is
      use type Rose.Objects.Object_Id;
   begin
      for Index in 1 .. Interrupt_Handler_Count loop
         declare
            It : Interrupt_Handler_Record renames
                   Interrupt_Handler_Table (Index);
         begin
            if It.Spec = Capability_Handler
              and then It.Handler_Object = Object
            then
               It.Handler_Cap := Move (It.Handler_Cap);
            end if;
         end;
      end loop;
   end Move_Cap_Handlers;

   ----------------------
   -- Next_Undelivered --
   ----------------------

   function Next_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Natural
   is
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Endpoint_Index;
   begin
      for Offset in 1 .. Interrupt_Handler_Count loop
         declare
            Index : constant Positive :=
                      (Last_Delivered + Offset - 1)
                      mod Interrupt_Handler_Count + 1;
            It    : Interrupt_Handler_Record renames
                      Interrupt_Handler_Table (Index);
         begin
            if It.Spec = Capability_Handler
              and then It.Undelivered
              and then It.Handler_Object = Object
              and then (Endpoint = 0 or else Endpoint_Of (It) = Endpoint)
            then
               return Index;
            end if;
         end;
      end loop;
      return 0;
   end Next_Undelivered;

   --------------------
   -- Send_Interrupt --
   --------------------

   function Send_Interrupt
     (Handler  : in out Interrupt_Handler_Record;
      Argument : Rose.Words.Word)
      return Boolean
   is
      Pid : constant Rose.Kernel.Processes.Process_Id :=
              Rose.Kernel.Processes.To_Process_Id (Handler.Handler_Object);
   begin
      if Pid = Rose.Kernel.Processes.Null_Process_Id then
         return False;
      end if;

      --  A process that is busy gets the interrupt when it next
      --  receives. It used to be queued, as a call is, but a process has
      --  one queued message, and its handlers all send to the same
      --  endpoint, so the interrupt of a second line on the same driver
      --  took the place of the first's, which was never acknowledged and
      --  stayed masked (#2016).

      Rose.Kernel.Processes.Checkpoint_Waits.Interrupt_Arrived
        (Pid, Taken => Rose.Kernel.Processes.Takes_Message_Now (Pid));

      if Rose.Kernel.Processes.Takes_Message_Now (Pid) then
         Handler.Undelivered := False;
         Send_Interrupt_Cap (Pid, Handler.Handler_Cap, Argument);
      else
         Handler.Undelivered := True;
         Handler.Argument := Argument;
      end if;
      return True;
   end Send_Interrupt;

   ------------------------
   -- Send_Interrupt_Cap --
   ------------------------

   procedure Send_Interrupt_Cap
     (Pid      : Rose.Kernel.Processes.Process_Id;
      Cap      : Rose.Capabilities.Capability;
      Argument : Rose.Words.Word)
   is
      use Rose.Invocation;
      Params : Rose.Invocation.Invocation_Record :=
                 Invocation_Record'
                   (Control        =>
                                 Control_Word'
                      (Flags          => (Send => True, Send_Words => True,
                                          others => False),
                       Last_Sent_Word => 0,
                       others => <>),
                    Cap            => Cap,
                    others         => <>);
      Layout : Rose.Capabilities.Layout.Capability_Layout;
   begin
      Rose.Kernel.Processes.Checkpoint_Waits.Interrupt_Taken (Pid);
      Rose.Kernel.Processes.Get_Cap (Pid, Cap, Layout);

      Params.Data (0) := Argument;
      Rose.Kernel.Processes.Send_To_Endpoint
        (From_Process_Id => Rose.Kernel.Processes.To_Process_Id (1),
         To_Process_Id   => Pid,
         Sender_Cap      => Params.Cap,
         Endpoint        => Layout.Header.Endpoint,
         Identifier      => Rose.Capabilities.Layout.Identifier_Of (Layout),
         Params          => Params,
         Kind            => Rose.Kernel.Processes.Interrupt);
   end Send_Interrupt_Cap;

   ----------------------
   -- Send_Undelivered --
   ----------------------

   procedure Send_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
   is
      Index : constant Natural := Next_Undelivered (Object, Endpoint);
      Pid   : constant Rose.Kernel.Processes.Process_Id :=
                Rose.Kernel.Processes.To_Process_Id (Object);
   begin
      if Index /= 0
        and then Pid /= Rose.Kernel.Processes.Null_Process_Id
        and then Rose.Kernel.Processes.Takes_Message_Now (Pid)
      then
         declare
            It : Interrupt_Handler_Record renames
                   Interrupt_Handler_Table (Index);
         begin
            It.Undelivered := False;
            Last_Delivered := Index;
            Send_Interrupt_Cap (Pid, It.Handler_Cap, It.Argument);
         end;
      end if;
   end Send_Undelivered;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Handler_Access)
   is
   begin
      if Interrupt_Table (Interrupt) = null then
         Interrupt_Table (Interrupt) := Handler;
      else
         declare
            It : Interrupt_Handler_Access :=
                   Interrupt_Table (Interrupt);
         begin
            while It.Next /= null loop
               It := It.Next;
            end loop;
            It.Next := Handler;
         end;
      end if;
   end Set_Handler;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Handler)
   is
   begin
      Interrupt_Handler_Count := Interrupt_Handler_Count + 1;
      Interrupt_Handler_Table (Interrupt_Handler_Count) :=
        (No_Argument_Handler, null, Handler);
      Set_Handler
        (Interrupt, Interrupt_Handler_Table (Interrupt_Handler_Count)'Access);
   end Set_Handler;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Word_Handler)
   is
   begin
      Interrupt_Handler_Count := Interrupt_Handler_Count + 1;
      Interrupt_Handler_Table (Interrupt_Handler_Count) :=
        (Word_Argument_Handler, null, Handler);
      Set_Handler
        (Interrupt, Interrupt_Handler_Table (Interrupt_Handler_Count)'Access);
   end Set_Handler;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Exception_Handler)
   is
   begin
      Interrupt_Handler_Count := Interrupt_Handler_Count + 1;
      Interrupt_Handler_Table (Interrupt_Handler_Count) :=
        (CPU_Exception_Handler, null, Handler);
      Set_Handler
        (Interrupt, Interrupt_Handler_Table (Interrupt_Handler_Count)'Access);
   end Set_Handler;

   -----------------
   -- Set_Handler --
   -----------------

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Object    : Rose.Objects.Object_Id;
      Cap       : Rose.Capabilities.Capability)
   is
   begin
      Interrupt_Handler_Count := Interrupt_Handler_Count + 1;
      Interrupt_Handler_Table (Interrupt_Handler_Count) :=
        (Capability_Handler, null, Object, Cap,
         Interrupt in 32 .. 47
         and then Rose.Arch.PIC.Is_Level_Triggered
           (Rose.Words.Word_8 (Natural (Interrupt) - 32)),
         False, False, 0);
      Set_Handler
        (Interrupt, Interrupt_Handler_Table (Interrupt_Handler_Count)'Access);
   end Set_Handler;

end Rose.Kernel.Interrupts;
