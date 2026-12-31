with Rose.Trace_Flags;
with Rose.Words;
with Rose.Kernel.Accounts;
with Rose.Kernel.Clock;
with Rose.Kernel.Debug;
with Rose.Kernel.Panic;

with Rose.Kernel.Heap;
with Rose.Kernel.Invocation;
with Rose.Kernel.Processes.Debug;
with Rose.Boot.Console;

package body Rose.Kernel.Processes.Queue is

   type Process_Queue_Type is
      record
         First, Last : Kernel_Process_Access;
      end record;

   Process_Queue : array (Process_Priority) of Process_Queue_Type :=
                     (others => (others => null));

   Last_Counter : Rose.Words.Word_64 := 0;
   --  The time-stamp counter at the last choice of a process, or zero
   --  before the first (#2363).

   --------------------
   -- Charge_Running --
   --------------------

   procedure Charge_Running is
      use type Rose.Words.Word_64;
      Now : constant Rose.Words.Word_64 := Rose.Kernel.Clock.Read_Counter;
   begin
      if Current_Process /= null and then Last_Counter /= 0 then
         declare
            Cycles : constant Rose.Words.Word_64 := Now - Last_Counter;
         begin
            Current_Process.CPU_Cycles :=
              Current_Process.CPU_Cycles + Cycles;

            --  And to the account it is charged to, and the account whose
            --  call it serves (ADR 0081, section 4; #2364).

            Rose.Kernel.Accounts.Charge_Cycles
              (Charged  => Current_Process.Account,
               Served   => Current_Process.Serving_Account,
               Endpoint => Current_Process.Serving_Endpoint,
               Process  => Rose.Words.Word (Current_Process.Pid),
               Cycles   => Cycles);
         end;
      end if;
      Last_Counter := Now;
   end Charge_Running;

   --------------------
   -- Choose_Process --
   --------------------

   procedure Choose_Process is
   begin

      --  The cycles since the last charge are the running process's,
      --  whether or not it is chosen again (ADR 0081, section 4; #2363).
      --  An interrupt that the kernel finishes resumes the process
      --  without a choice, so its cycles are charged at the next one.

      Charge_Running;

      if Have_Process_Handlers
        and then Entry_Of (Mem_Process).State = Blocked
        and then Rose.Kernel.Heap.Available_Heap <= 64 * 1024
      then
         Expand_Heap (128 * 1024);
      end if;

      if not Image_Write_Active then

         --  A process that is given a reply has it copied into its
         --  invocation record on the way out, so the record is checked
         --  first. If it fails, the reply is held for mem's page fault,
         --  the process is no longer ready, and another is chosen (#715).

         Choose : loop
            Next_Process := null;
            for I in Process_Queue'Range loop
               if Process_Queue (I).First /= null then
                  declare
                     It : Kernel_Process_Access := Process_Queue (I).First;
                  begin
                     --  A suspended process keeps its place and its
                     --  state, but isn't chosen (ADR 0006, section 3;
                     --  #1074).

                     while It /= null loop
                        exit when It.State = Ready
                          and then not It.Flags (Suspended);
                        It := It.Queue_Next;
                     end loop;

                     if It /= null then
                        Next_Process := It;
                        exit;
                     end if;
                  end;
               end if;
            end loop;

            exit Choose when Next_Process = null
              or else not Next_Process.Flags (Invoke_Reply);

            declare
               Writable : Boolean;
            begin
               Check_Reply_Record (Next_Process.Pid, Writable);
               exit Choose when Writable;
            end;
         end loop Choose;

         Current_Process := Next_Process;

      end if;

      if Current_Process = null then
         Rose.Kernel.Panic.Panic ("no processes");
      end if;

      Resume_Current_Process;

   end Choose_Process;

   ---------------------
   -- Dequeue_Process --
   ---------------------

   procedure Dequeue_Process
     (Process : Rose.Kernel.Processes.Process_Id)
   is
      P : constant Kernel_Process_Access :=
            Entry_Of (Process);
      Q : Process_Queue_Type renames
            Process_Queue (P.Priority);
   begin
      if Q.First = P then
         Q.First := P.Queue_Next;
         if Q.First = null then
            Q.Last := null;
         end if;
      else
         declare
            It : Kernel_Process_Access := Q.First;
         begin
            while It.Queue_Next /= null
              and then It.Queue_Next /= P
            loop
               It := It.Queue_Next;
            end loop;
            if It.Queue_Next = null then
               Rose.Kernel.Panic.Panic
                 ("attempted to dequeue unqueued process: ",
                  Rose.Words.Word (Process));
            else
               It.Queue_Next := P.Queue_Next;
               if Q.Last = P then
                  Q.Last := It;
               end if;
            end if;
         end;
      end if;

      P.Queue_Next := null;
   end Dequeue_Process;

   ----------------------
   -- Quantum_Finished --
   ----------------------

   procedure Quantum_Finished (Process : Rose.Kernel.Processes.Process_Id) is
   begin
      Dequeue_Process (Process);
      Queue_Process (Process);
   end Quantum_Finished;

   -------------------
   -- Queue_Process --
   -------------------

   procedure Queue_Process
     (Process : Rose.Kernel.Processes.Process_Id)
   is
      P : constant Kernel_Process_Access :=
            Entry_Of (Process);
      Q : Process_Queue_Type renames
            Process_Queue (P.Priority);
   begin
      P.Queue_Next := null;
      if Q.First = null then
         Q.First := P;
         Q.Last := P;
      else
         Q.Last.Queue_Next := P;
         Q.Last := P;
      end if;
   end Queue_Process;

   --------------------
   -- Remove_Process --
   --------------------

   procedure Remove_Process
     (Process : Rose.Kernel.Processes.Process_Id)
   is
      P : constant Kernel_Process_Access :=
            Entry_Of (Process);
   begin
      for Q of Process_Queue loop
         if Q.First = P then
            Q.First := P.Queue_Next;
            if Q.First = null then
               Q.Last := null;
            end if;
         else
            declare
               It : Kernel_Process_Access := Q.First;
            begin
               while It /= null and then It.Queue_Next /= P loop
                  It := It.Queue_Next;
               end loop;
               if It /= null then
                  It.Queue_Next := P.Queue_Next;
                  if Q.Last = P then
                     Q.Last := It;
                  end if;
               end if;
            end;
         end if;
      end loop;

      P.Queue_Next := null;
   end Remove_Process;

   ----------------------------
   -- Resume_Current_Process --
   ----------------------------

   procedure Resume_Current_Process is
      Log         : constant Boolean :=
                      Traces (Current_Process_Id,
                              Rose.Trace_Flags.Replies);
      Log_Details : constant Boolean := False;
   begin
      Invocation_Reply := (if Current_Process.Flags (Invoke_Reply)
                           then 1 else 0);
      Interrupted_Resume := (if Current_Process.Flags (Interrupt_Resume)
                             then 1 else 0);

      if not Current_Process.Flags (Invoke_Reply)
        and then not Current_Process.Flags (Interrupt_Resume)
      then
         if Log then
            Debug.Put (Current_Process_Id);
            Rose.Boot.Console.Put (": resuming with no reply");
            Rose.Boot.Console.New_Line;
            if Log_Details then
               Debug.Report_Process (Current_Process_Id);
            end if;
         end if;
      end if;

      if Current_Process.Flags (Invoke_Reply) then
         if Log then
            Rose.Kernel.Debug.Put_Call
              ("reply",
               Cap_Layout
                 (Current_Process_Id,
                  Current_Process.Current_Params.Cap),
               Current_Process.Current_Params);

            if Log_Details then
               Debug.Report_Process (Current_Process.Pid);
            end if;
         end if;

         Process_Invocation_Record := Current_Process.Current_Params;
         Current_Process.Flags (Invoke_Reply) := False;

         if Poison_Invocations then
            Rose.Kernel.Invocation.Poison_Unsent
              (Process_Invocation_Record);
         end if;
      end if;

      if Current_Process.Flags (Interrupt_Resume) then
         if Log then
            if Log_Details then
               Rose.Boot.Console.Put (Rose.Words.Word_8 (Current_Process_Id));
               Rose.Boot.Console.Put (": resuming from interrupt");
               Rose.Boot.Console.New_Line;
               Debug.Report_Process (Current_Process_Id);
            end if;
         end if;
         Current_Process.Flags (Interrupt_Resume) := False;
      end if;

      Idle_State := (if Current_Process_Id = 1 then 1 else 0);

   end Resume_Current_Process;

end Rose.Kernel.Processes.Queue;
