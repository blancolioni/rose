with Rose.Capabilities.Layout;
with Rose.Invocation;

with Rose.Arch.PIC;

with Rose.Boot.Console;
with Rose.Kernel.Processes;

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

   function Send_Interrupt_Cap
     (To_Object : Rose.Objects.Object_Id;
      Cap       : Rose.Capabilities.Capability;
      Argument  : Rose.Words.Word)
      return Boolean;
   --  Send the interrupt to Cap of the process To_Object, and return True,
   --  or return False if there is no such process.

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
               if Send_Interrupt_Cap
                 (It.Handler_Object, It.Handler_Cap, Argument)
               then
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

   ------------------------
   -- Send_Interrupt_Cap --
   ------------------------

   function Send_Interrupt_Cap
     (To_Object : Rose.Objects.Object_Id;
      Cap       : Rose.Capabilities.Capability;
      Argument  : Rose.Words.Word)
      return Boolean
   is
      use Rose.Invocation;
      Pid : constant Rose.Kernel.Processes.Process_Id :=
              Rose.Kernel.Processes.To_Process_Id (To_Object);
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
      if Pid = Rose.Kernel.Processes.Null_Process_Id then
         return False;
      end if;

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
      return True;
   end Send_Interrupt_Cap;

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
         False);
      Set_Handler
        (Interrupt, Interrupt_Handler_Table (Interrupt_Handler_Count)'Access);
   end Set_Handler;

end Rose.Kernel.Interrupts;
