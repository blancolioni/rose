------------------------------------------------------------------------------
--                                                                          --
--                GNU ADA RUN-TIME LIBRARY (GNARL) COMPONENTS               --
--                                                                          --
--    S Y S T E M . T A S K _ P R I M I T I V E S . O P E R A T I O N S     --
--                                                                          --
--                                 B o d y                                  --
--                                                                          --
--         Copyright (C) 1992-2026, Free Software Foundation, Inc.          --
--                                                                          --
-- GNARL is free software; you can  redistribute it  and/or modify it under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  GNAT is distributed in the hope that it will be useful, but WITH- --
-- OUT ANY WARRANTY;  without even the  implied warranty of MERCHANTABILITY --
-- or FITNESS FOR A PARTICULAR PURPOSE.                                     --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation.               --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.                                          --
--                                                                          --
-- GNARL was developed by the GNARL team at Florida State University.       --
-- Extensive contributions were provided by Ada Core Technologies, Inc.     --
--                                                                          --
------------------------------------------------------------------------------

--  The Rose version (#363): each task is a thread of Rose.Threads, the
--  scheduler library (ADR 0043), in the task's own process. Threads switch
--  only when one blocks or yields, until the kernel can preempt them
--  (#1070), so a lock is a hold on switching (Rose.Threads.Hold_Switching):
--  nothing else runs until it is released, and a task that sleeps with its
--  lock held releases the hold while it sleeps, as a condition variable
--  releases its mutex. The time is Rose.Clock_Source's monotonic clock, and
--  a timed wait waits for the scheduler's timer, so it needs the
--  Time.Clock_Service and Time.Timer_Service roles.
--
--  Rose.Threads isn't preelaborated, and this unit is, so it calls the
--  scheduler through the names that Rose.Threads exports. Abort ends a
--  task's wait, so it takes effect where the task blocks; a task that is
--  running sees it when it next blocks or reaches an abort completion point.
--  There are no interrupt tasks. Priorities order the ready threads, and
--  are fixed when the task is created.

with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;

with Interfaces.C;

with System.OS_Primitives;
with System.Storage_Elements;

with Rose.Clock_Source;
with Rose.Words;

package body System.Task_Primitives.Operations is

   use System.Tasking;
   use System.OS_Primitives;
   use type Rose.Words.Word_64;

   Environment_Task_Id : Task_Id;
   --  The task that runs the main program, on the process's first thread.

   Next_Serial_Number : Task_Serial_Number := 100;
   --  The serial number of the next task that is created.

   --  Rose.Threads, through the names that it exports.

   function Thread_Create
     (Code       : System.Address;
      Argument   : System.Address;
      Stack      : System.Address;
      Stack_Size : Integer;
      Buffer     : System.Address;
      Priority   : Integer)
      return Integer
     with Import, Convention => C,
          External_Name => "__rose_threads_create";

   Buffer_Size : constant := 4096;
   --  Rose.Threads.Buffer_Size: each task's invocation buffer, which is
   --  page-aligned (#2115).

   function Thread_Current return Integer
     with Import, Convention => C,
          External_Name => "__rose_threads_current";

   function Thread_Has_Ended (Thread : Integer) return Integer
     with Import, Convention => C,
          External_Name => "__rose_threads_has_ended";

   procedure Thread_Set_Data (Data : System.Address)
     with Import, Convention => C,
          External_Name => "__rose_threads_set_data";

   function Thread_Data return System.Address
     with Import, Convention => C,
          External_Name => "__rose_threads_data";

   procedure Thread_Suspend
     with Import, Convention => C,
          External_Name => "__rose_threads_suspend";

   function Thread_Suspend_Until
     (Deadline : Rose.Words.Word_64)
      return Integer
     with Import, Convention => C,
          External_Name => "__rose_threads_suspend_until";

   procedure Thread_Resume (Thread : Integer)
     with Import, Convention => C,
          External_Name => "__rose_threads_resume";

   procedure Thread_Yield
     with Import, Convention => C,
          External_Name => "__rose_threads_yield";

   procedure Thread_Hold
     with Import, Convention => C,
          External_Name => "__rose_threads_hold";

   procedure Thread_Release
     with Import, Convention => C,
          External_Name => "__rose_threads_release";

   function Thread_Has_Time return Integer
     with Import, Convention => C,
          External_Name => "__rose_threads_has_time";

   function Malloc (Size : Interfaces.C.size_t) return System.Address
     with Import, Convention => C, External_Name => "__gnat_malloc";

   procedure Free (Item : System.Address)
     with Import, Convention => C, External_Name => "__gnat_free";

   function To_Task_Id is
     new Ada.Unchecked_Conversion (System.Address, Task_Id);

   function To_Address is
     new Ada.Unchecked_Conversion (Task_Id, System.Address);

   function To_Nanoseconds is
     new Ada.Unchecked_Conversion (Duration, Rose.Words.Word_64);

   function To_Duration is
     new Ada.Unchecked_Conversion (Rose.Words.Word_64, Duration);
   --  Duration counts nanoseconds in 64 bits, as Rose's clocks do.

   function Deadline
     (Time : Duration;
      Mode : ST.Delay_Modes;
      Now  : Duration)
      return Duration;
   --  The monotonic time at which a wait of Time, in Mode, ends.

   procedure Check_Time (Self_ID : Task_Id);
   --  Raise Program_Error if the scheduler has no clock and timer, unless
   --  the environment task is finishing, which waits a little for the
   --  other tasks (System.Tasking.Stages.Finalize_Global_Tasks).

   function Has_Time return Boolean is (Thread_Has_Time /= 0);

   ----------------
   -- Abort_Task --
   ----------------

   procedure Abort_Task (T : Task_Id) is
   begin
      --  A task that waits goes on, and finds the abort; one that runs
      --  finds it at its next wait.

      if T.Common.LL.Thread /= 0 then
         Thread_Resume (T.Common.LL.Thread);
      end if;
   end Abort_Task;

   ---------------------
   -- ATCB_Allocation --
   ---------------------

   package body ATCB_Allocation is

      ---------------
      -- Free_ATCB --
      ---------------

      procedure Free_ATCB (T : Task_Id) is
         Tmp     : Task_Id := T;
         Is_Self : constant Boolean := T = Self;

         procedure Free is new
           Ada.Unchecked_Deallocation (Ada_Task_Control_Block, Task_Id);

      begin
         if Is_Self then

            --  The task frees its own control block: Self is a local one
            --  while it does, as in GNAT's version.

            declare
               Local_ATCB : aliased Ada_Task_Control_Block (0);
            begin
               Local_ATCB.Common.LL.Thread := T.Common.LL.Thread;
               Local_ATCB.Common.Current_Priority :=
                 T.Common.Current_Priority;
               Thread_Set_Data (Local_ATCB'Address);
               Free (Tmp);
               Thread_Set_Data (System.Null_Address);
            end;
         else
            Free (Tmp);
         end if;
      end Free_ATCB;

      --------------
      -- New_ATCB --
      --------------

      function New_ATCB (Entry_Num : Task_Entry_Index) return Task_Id is
      begin
         return new Ada_Task_Control_Block (Entry_Num);
      end New_ATCB;

   end ATCB_Allocation;

   ----------------
   -- Check_Exit --
   ----------------

   function Check_Exit (Self_ID : ST.Task_Id) return Boolean is
      pragma Unreferenced (Self_ID);
   begin
      return True;
   end Check_Exit;

   --------------------
   -- Check_No_Locks --
   --------------------

   function Check_No_Locks (Self_ID : ST.Task_Id) return Boolean is
      pragma Unreferenced (Self_ID);
   begin
      return True;
   end Check_No_Locks;

   ----------------
   -- Check_Time --
   ----------------

   procedure Check_Time (Self_ID : Task_Id) is
   begin
      if not Has_Time
        and then not (Self_ID = Environment_Task_Id
                      and then not Self_ID.Callable)
      then
         raise Program_Error with
           "a timed wait needs the Time.Clock_Service and "
           & "Time.Timer_Service roles";
      end if;
   end Check_Time;

   -------------------
   -- Continue_Task --
   -------------------

   function Continue_Task (T : ST.Task_Id) return Boolean is
      pragma Unreferenced (T);
   begin
      return False;
   end Continue_Task;

   -----------------
   -- Create_Task --
   -----------------

   procedure Create_Task
     (T          : Task_Id;
      Wrapper    : System.Address;
      Stack_Size : System.Parameters.Size_Type;
      Priority   : System.Any_Priority;
      Succeeded  : out Boolean)
   is
      use System.Storage_Elements;

      --  One block holds the task's invocation buffer, page-aligned, and
      --  then its stack (#2115). The extra page leaves room to align the
      --  buffer, and what isn't needed for that goes to the stack.

      Total  : constant Storage_Count :=
                 Storage_Count (Stack_Size) + 2 * Buffer_Size;
      Block  : constant System.Address :=
                 Malloc (Interfaces.C.size_t (Total));
      Buffer : System.Address;
      Stack  : System.Address;
      Thread : Integer;
   begin
      if Block = System.Null_Address then
         Succeeded := False;
         return;
      end if;

      Buffer :=
        System.Storage_Elements.To_Address
          ((To_Integer (Block) + Buffer_Size - 1)
           / Buffer_Size * Buffer_Size);
      Stack := Buffer + Storage_Offset'(Buffer_Size);

      --  The thread runs Wrapper (T): Task_Wrapper's Self_ID is an
      --  address, as Rose.Threads' argument is.

      Thread :=
        Thread_Create
          (Code       => Wrapper,
           Argument   => To_Address (T),
           Stack      => Stack,
           Stack_Size =>
             Integer (To_Integer (Block) + Integer_Address (Total)
                      - To_Integer (Stack)),
           Buffer     => Buffer,
           Priority   => Integer (Priority));

      if Thread = 0 then
         Free (Block);
         Succeeded := False;
         return;
      end if;

      T.Common.LL.Thread := Thread;
      T.Common.LL.Stack := Block;
      Succeeded := True;
   end Create_Task;

   --  GCC 15's spec declares the suspension objects' operations, and GCC
   --  16's Is_Task_Context instead: the body has them all, and the ones
   --  that a compiler's spec doesn't declare aren't used. Around each,
   --  warnings that it isn't used are off, and so is the style check that
   --  wants a spec, since the other compiler's spec has one.

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   -------------------
   -- Current_State --
   -------------------

   function Current_State (S : Suspension_Object) return Boolean is
   begin
      return S.State;
   end Current_State;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   --------------
   -- Deadline --
   --------------

   function Deadline
     (Time : Duration;
      Mode : ST.Delay_Modes;
      Now  : Duration)
      return Duration
   is
   begin
      if Mode = Relative then
         return Duration'Min (Time, Max_Sensible_Delay) + Now;
      elsif Mode = Absolute_RT then
         return Duration'Min (Now + Max_Sensible_Delay, Time);
      else
         return Duration'Min
           (Now + Max_Sensible_Delay,
            Time + Now - OS_Primitives.Clock);
      end if;
   end Deadline;

   ----------------
   -- Enter_Task --
   ----------------

   procedure Enter_Task (Self_ID : Task_Id) is
   begin
      Self_ID.Common.LL.Thread := Thread_Current;
      Thread_Set_Data (To_Address (Self_ID));
   end Enter_Task;

   ----------------------
   -- Environment_Task --
   ----------------------

   function Environment_Task return Task_Id is
   begin
      return Environment_Task_Id;
   end Environment_Task;

   ---------------
   -- Exit_Task --
   ---------------

   procedure Exit_Task is
   begin
      Thread_Set_Data (System.Null_Address);
   end Exit_Task;

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   --------------
   -- Finalize --
   --------------

   procedure Finalize (S : in out Suspension_Object) is
      pragma Unreferenced (S);
   begin
      null;
   end Finalize;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   -------------------
   -- Finalize_Lock --
   -------------------

   procedure Finalize_Lock (L : not null access Lock) is
      pragma Unreferenced (L);
   begin
      null;
   end Finalize_Lock;

   procedure Finalize_Lock
     (L : not null access System.OS_Locks.RTS_Lock)
   is
      pragma Unreferenced (L);
   begin
      null;
   end Finalize_Lock;

   ------------------
   -- Finalize_TCB --
   ------------------

   procedure Finalize_TCB (T : Task_Id) is
   begin
      --  A task's stack is freed once its thread has ended. A task that
      --  frees its own control block is still on its stack, which is
      --  left.

      if T.Common.LL.Stack /= System.Null_Address
        and then T /= Self
        and then (T.Common.LL.Thread = 0
                  or else Thread_Has_Ended (T.Common.LL.Thread) /= 0)
      then
         Free (T.Common.LL.Stack);
         T.Common.LL.Stack := System.Null_Address;
      end if;

      ATCB_Allocation.Free_ATCB (T);
   end Finalize_TCB;

   ------------------
   -- Get_Priority --
   ------------------

   function Get_Priority (T : Task_Id) return System.Any_Priority is
   begin
      return T.Common.Current_Priority;
   end Get_Priority;

   -------------------
   -- Get_Thread_Id --
   -------------------

   function Get_Thread_Id (T : ST.Task_Id) return OSI.Thread_Id is
   begin
      return T.Common.LL.Thread;
   end Get_Thread_Id;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Environment_Task : Task_Id) is
   begin
      Environment_Task_Id := Environment_Task;
      Enter_Task (Environment_Task);
   end Initialize;

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   procedure Initialize (S : in out Suspension_Object) is
   begin
      S.State := False;
      S.Waiting := False;
      S.Waiter := 0;
   end Initialize;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   ---------------------
   -- Initialize_Lock --
   ---------------------

   procedure Initialize_Lock
     (Prio : System.Any_Priority;
      L    : not null access Lock)
   is
   begin
      L.Ceiling := Prio;
   end Initialize_Lock;

   procedure Initialize_Lock
     (L     : not null access System.OS_Locks.RTS_Lock;
      Level : Lock_Level)
   is
      pragma Unreferenced (L, Level);
   begin
      null;
   end Initialize_Lock;

   --------------------
   -- Initialize_TCB --
   --------------------

   procedure Initialize_TCB (Self_ID : Task_Id; Succeeded : out Boolean) is
   begin
      Self_ID.Serial_Number := Next_Serial_Number;
      Next_Serial_Number := Next_Serial_Number + 1;
      Self_ID.Common.LL.Thread := 0;
      Self_ID.Common.LL.Stack := System.Null_Address;
      Succeeded := True;
   end Initialize_TCB;

   ---------------------
   -- Is_Task_Context --
   ---------------------

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   function Is_Task_Context return Boolean is
   begin
      return True;
   end Is_Task_Context;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   -------------------
   -- Is_Valid_Task --
   -------------------

   function Is_Valid_Task return Boolean is
   begin
      return Thread_Data /= System.Null_Address;
   end Is_Valid_Task;

   --------------
   -- Lock_RTS --
   --------------

   procedure Lock_RTS is
   begin
      Thread_Hold;
   end Lock_RTS;

   ---------------------
   -- Monotonic_Clock --
   ---------------------

   function Monotonic_Clock return Duration is
   begin
      return To_Duration (Rose.Clock_Source.Monotonic);
   end Monotonic_Clock;

   ---------------
   -- Read_Lock --
   ---------------

   procedure Read_Lock
     (L                 : not null access Lock;
      Ceiling_Violation : out Boolean)
   is
   begin
      Write_Lock (L, Ceiling_Violation);
   end Read_Lock;

   -----------------------------
   -- Register_Foreign_Thread --
   -----------------------------

   function Register_Foreign_Thread return Task_Id is
   begin
      --  A thread of Rose.Threads that isn't a task, such as one that a
      --  program creates itself, shares the environment task's state:
      --  its secondary stack and its current exception, as every thread
      --  did before the run-time system had tasks. It can't make entry
      --  calls of its own.

      if Environment_Task_Id = null then
         return (raise Program_Error with
                   "a thread that isn't a task used tasking");
      end if;
      return Environment_Task_Id;
   end Register_Foreign_Thread;

   -----------------
   -- Resume_Task --
   -----------------

   function Resume_Task
     (T           : ST.Task_Id;
      Thread_Self : OSI.Thread_Id) return Boolean
   is
      pragma Unreferenced (T, Thread_Self);
   begin
      return False;
   end Resume_Task;

   -------------------
   -- RT_Resolution --
   -------------------

   function RT_Resolution return Duration is
   begin
      return 0.000_000_001;
   end RT_Resolution;

   ----------
   -- Self --
   ----------

   function Self return Task_Id is
      Data : constant System.Address := Thread_Data;
   begin
      if Data = System.Null_Address then
         return Register_Foreign_Thread;
      end if;
      return To_Task_Id (Data);
   end Self;

   -----------------
   -- Set_Ceiling --
   -----------------

   procedure Set_Ceiling
     (L    : not null access Lock;
      Prio : System.Any_Priority)
   is
   begin
      L.Ceiling := Prio;
   end Set_Ceiling;

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   ---------------
   -- Set_False --
   ---------------

   procedure Set_False (S : in out Suspension_Object) is
   begin
      S.State := False;
   end Set_False;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   ------------------
   -- Set_Priority --
   ------------------

   procedure Set_Priority
     (T                   : Task_Id;
      Prio                : System.Any_Priority;
      Loss_Of_Inheritance : Boolean := False)
   is
      pragma Unreferenced (Loss_Of_Inheritance);
   begin
      T.Common.Current_Priority := Prio;
   end Set_Priority;

   -----------------------
   -- Set_Task_Affinity --
   -----------------------

   procedure Set_Task_Affinity (T : ST.Task_Id) is
      pragma Unreferenced (T);
   begin
      null;
   end Set_Task_Affinity;

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   --------------
   -- Set_True --
   --------------

   procedure Set_True (S : in out Suspension_Object) is
   begin
      Thread_Hold;
      if S.Waiting then
         S.Waiting := False;
         S.State := False;
         Thread_Resume (S.Waiter);
      else
         S.State := True;
      end if;
      Thread_Release;
   end Set_True;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   -----------
   -- Sleep --
   -----------

   procedure Sleep
     (Self_ID : Task_Id;
      Reason  : System.Tasking.Task_States)
   is
      pragma Unreferenced (Self_ID, Reason);
   begin
      Thread_Suspend;
   end Sleep;

   -----------------
   -- Stack_Guard --
   -----------------

   procedure Stack_Guard (T : ST.Task_Id; On : Boolean) is
      pragma Unreferenced (T, On);
   begin
      null;
   end Stack_Guard;

   --------------------
   -- Stop_All_Tasks --
   --------------------

   procedure Stop_All_Tasks is
   begin
      null;
   end Stop_All_Tasks;

   ---------------
   -- Stop_Task --
   ---------------

   function Stop_Task (T : ST.Task_Id) return Boolean is
      pragma Unreferenced (T);
   begin
      return False;
   end Stop_Task;

   ------------------
   -- Suspend_Task --
   ------------------

   function Suspend_Task
     (T           : ST.Task_Id;
      Thread_Self : OSI.Thread_Id) return Boolean
   is
      pragma Unreferenced (T, Thread_Self);
   begin
      return False;
   end Suspend_Task;

   pragma Warnings (Off, "is not referenced");
   pragma Style_Checks (Off);
   ------------------------
   -- Suspend_Until_True --
   ------------------------

   procedure Suspend_Until_True (S : in out Suspension_Object) is
   begin
      Thread_Hold;
      if S.Waiting then
         Thread_Release;
         raise Program_Error with "a task already waits on the object";
      elsif S.State then
         S.State := False;
         Thread_Release;
      else

         --  Suspend releases the hold while the task waits, and Set_True
         --  resumes it; a Resume that comes first isn't lost.

         S.Waiting := True;
         S.Waiter := Thread_Current;
         Thread_Suspend;
         Thread_Release;
      end if;
   end Suspend_Until_True;
   pragma Style_Checks (On);
   pragma Warnings (On, "is not referenced");

   -----------------
   -- Timed_Delay --
   -----------------

   procedure Timed_Delay
     (Self_ID : Task_Id;
      Time    : Duration;
      Mode    : ST.Delay_Modes)
   is
   begin
      if not Has_Time then
         raise Program_Error with
           "a delay needs the Time.Clock_Service and Time.Timer_Service "
           & "roles";
      end if;

      Write_Lock (Self_ID);

      declare
         Now : constant Duration := Monotonic_Clock;
         Abs_Time : constant Duration := Deadline (Time, Mode, Now);
      begin
         if Abs_Time > Now then
            Self_ID.Common.State := Delay_Sleep;
            loop
               exit when
                 Self_ID.Pending_ATC_Level < Self_ID.ATC_Nesting_Level;
               exit when
                 Thread_Suspend_Until (To_Nanoseconds (Abs_Time)) = 0;
            end loop;
            Self_ID.Common.State := Runnable;
         end if;
      end;

      Unlock (Self_ID);
      Yield;
   end Timed_Delay;

   -----------------
   -- Timed_Sleep --
   -----------------

   procedure Timed_Sleep
     (Self_ID  : Task_Id;
      Time     : Duration;
      Mode     : ST.Delay_Modes;
      Reason   : System.Tasking.Task_States;
      Timedout : out Boolean;
      Yielded  : out Boolean)
   is
      pragma Unreferenced (Reason);
   begin
      Timedout := True;
      Yielded := False;

      Check_Time (Self_ID);

      if not Has_Time then
         Yield;
         Yielded := True;
         return;
      end if;

      declare
         Now      : constant Duration := Monotonic_Clock;
         Abs_Time : constant Duration := Deadline (Time, Mode, Now);
      begin
         if Abs_Time > Now
           and then Self_ID.Pending_ATC_Level >= Self_ID.ATC_Nesting_Level
         then
            Timedout :=
              Thread_Suspend_Until (To_Nanoseconds (Abs_Time)) = 0;
         end if;
      end;
   end Timed_Sleep;

   ------------
   -- Unlock --
   ------------

   procedure Unlock (L : not null access Lock) is
      pragma Unreferenced (L);
   begin
      Thread_Release;
   end Unlock;

   procedure Unlock (L : not null access System.OS_Locks.RTS_Lock) is
      pragma Unreferenced (L);
   begin
      Thread_Release;
   end Unlock;

   procedure Unlock (T : Task_Id) is
      pragma Unreferenced (T);
   begin
      Thread_Release;
   end Unlock;

   ----------------
   -- Unlock_RTS --
   ----------------

   procedure Unlock_RTS is
   begin
      Thread_Release;
   end Unlock_RTS;

   ------------
   -- Wakeup --
   ------------

   procedure Wakeup (T : Task_Id; Reason : System.Tasking.Task_States) is
      pragma Unreferenced (Reason);
   begin
      if T.Common.LL.Thread /= 0 then
         Thread_Resume (T.Common.LL.Thread);
      end if;
   end Wakeup;

   ----------------
   -- Write_Lock --
   ----------------

   procedure Write_Lock
     (L                 : not null access Lock;
      Ceiling_Violation : out Boolean)
   is
      pragma Unreferenced (L);
   begin
      Ceiling_Violation := False;
      Thread_Hold;
   end Write_Lock;

   procedure Write_Lock (L : not null access System.OS_Locks.RTS_Lock) is
      pragma Unreferenced (L);
   begin
      Thread_Hold;
   end Write_Lock;

   procedure Write_Lock (T : Task_Id) is
      pragma Unreferenced (T);
   begin
      Thread_Hold;
   end Write_Lock;

   -----------
   -- Yield --
   -----------

   procedure Yield (Do_Yield : Boolean := True) is
   begin
      if Do_Yield then
         Thread_Yield;
      end if;
   end Yield;

end System.Task_Primitives.Operations;
