with Ada.Exceptions;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Clock;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.Threads;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Open_Hold.Client;
with Rose.Interfaces.Time.Timer.Client;

package body Thread_Holder is

   use type Rose.Invocation.Invocation_Error;
   use type Rose.Threads.Thread_Id;
   use type Rose.Words.Word_64;

   Millisecond : constant Rose.Words.Word_64 := 1_000_000;

   Stack_Size : constant := 16_384;

   Caller_Stack   : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;
   Answerer_Stack : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;
   Sharer_Stack   : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;

   Timer      : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Held       : Rose.Interfaces.Open_Hold.Client.Open_Hold_Client;
   Wait_Cap   : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   Answer_Cap : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;

   Replies    : Natural := 0;
   Last_Value : Natural := 0;
   --  The answers that the caller has had, and the last of them.

   Rounds : Natural := 0;
   --  The answers that the answerer has given.

   Shared_Rounds : Natural := 0;
   X, Y          : Natural := 0;
   --  The sharer's rounds, and the state that it changes with switching
   --  held: X and Y are always equal when it isn't.

   Failed           : Boolean := False;
   Reported_Start   : Boolean := False;
   Restored         : Boolean := False;
   Reported_Restore : Boolean := False;

   Restore_Replies : Natural := 0;
   Restore_Rounds  : Natural := 0;
   Restore_Shared  : Natural := 0;
   --  Each thread's count when the restore notice came.

   procedure Answerer (Argument : System.Address);
   --  Wait a while, and answer Held's waiting call, again and again.

   procedure Caller (Argument : System.Address);
   --  Call Held's Wait, again and again, and check that the answers come
   --  in order.

   procedure Check_Progress;
   --  Say so when all three threads have run a few times, once at the
   --  start and once after a restore.

   procedure Fail (Message : String);

   procedure On_Restored;
   --  The restore notice: note each thread's count.

   procedure Put (Text : String);

   function Read_Clock return Rose.Words.Word_64;

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;

   procedure Sharer (Argument : System.Address);
   --  Change X and Y with switching held, and check them, again and
   --  again.

   --------------
   -- Answerer --
   --------------

   procedure Answerer (Argument : System.Address) is
      pragma Unreferenced (Argument);
   begin
      loop
         Rose.Threads.Delay_For (300 * Millisecond);
         Rounds := Rounds + 1;

         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Answer_Cap);
            Rose.System_Calls.Send_Word (Params, Rounds);
            Rose.Threads.Call (Params);
            if Params.Control.Flags (Rose.Invocation.Error) then
               Fail ("the call to Answer failed");
            end if;
         end;

         Check_Progress;
      end loop;
   exception
      when E : others =>
         Fail ("answerer raised " & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
   end Answerer;

   ------------
   -- Caller --
   ------------

   procedure Caller (Argument : System.Address) is
      pragma Unreferenced (Argument);
   begin
      loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Wait_Cap);
            Rose.System_Calls.Receive_Words (Params, 1);
            Rose.Threads.Call (Params);

            --  A restore ends a call that nothing restored can answer
            --  (#1068); Held is restored, so its calls go on, but the
            --  call is made again if it ends anyway.

            if Params.Control.Flags (Rose.Invocation.Error) then
               if Params.Control.Error /= Rose.Invocation.Restarted then
                  Fail ("the call to Wait failed");
                  Rose.Threads.Delay_For (1_000 * Millisecond);
               end if;
            else
               declare
                  Value : constant Natural :=
                            Natural (Rose.System_Calls.Get_Word (Params, 0));
               begin
                  if Value <= Last_Value then
                     Fail ("Wait's answers came out of order");
                  end if;
                  Last_Value := Value;
                  Replies := Replies + 1;
               end;
            end if;
         end;

         Check_Progress;
      end loop;
   exception
      when E : others =>
         Fail ("caller raised " & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
   end Caller;

   --------------------
   -- Check_Progress --
   --------------------

   procedure Check_Progress is
   begin
      if Failed then
         return;
      end if;

      if not Reported_Start
        and then Replies >= 3
        and then Rounds >= 3
        and then Shared_Rounds >= 3
      then
         Reported_Start := True;
         Put ("running three threads: ok");
      end if;

      if Restored
        and then not Reported_Restore
        and then Replies >= Restore_Replies + 3
        and then Rounds >= Restore_Rounds + 3
        and then Shared_Rounds >= Restore_Shared + 3
      then
         Reported_Restore := True;
         Put ("restored: the three threads carried on: ok");
      end if;
   end Check_Progress;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability;
      Held          : Rose.Capabilities.Capability)
   is
      Created : Rose.Threads.Thread_Id;
   begin
      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Rose.Interfaces.Time.Timer.Client.Open (Thread_Holder.Timer, Timer);
      Rose.Interfaces.Open_Hold.Client.Open (Thread_Holder.Held, Held);
      Wait_Cap :=
        Rose.Interfaces.Open_Hold.Client.Get_Wait_Cap (Thread_Holder.Held);
      Answer_Cap :=
        Rose.Interfaces.Open_Hold.Client.Get_Answer_Cap
          (Thread_Holder.Held);

      Rose.Threads.Use_Time (Read_Clock'Access, Set_Timer'Access);
      Rose.Threads.Set_Restored_Handler (On_Restored'Access);

      Created := Rose.Threads.Create
        (Caller'Access, System.Null_Address,
         Caller_Stack'Address, Stack_Size);
      if Created /= Rose.Threads.Null_Thread then
         Created := Rose.Threads.Create
           (Answerer'Access, System.Null_Address,
            Answerer_Stack'Address, Stack_Size);
      end if;
      if Created /= Rose.Threads.Null_Thread then
         Created := Rose.Threads.Create
           (Sharer'Access, System.Null_Address,
            Sharer_Stack'Address, Stack_Size);
      end if;

      if Created = Rose.Threads.Null_Thread then
         Fail ("a thread wasn't created");
      end if;
   end Create_Server;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      if not Failed then
         Failed := True;
         Put ("FAIL: " & Message);
      end if;
   end Fail;

   -----------------
   -- On_Restored --
   -----------------

   procedure On_Restored is
   begin
      Restored := True;
      Restore_Replies := Replies;
      Restore_Rounds := Rounds;
      Restore_Shared := Shared_Rounds;
   end On_Restored;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Ada.Text_IO.Put_Line ("hold_threads: " & Text);
   end Put;

   ----------------
   -- Read_Clock --
   ----------------

   function Read_Clock return Rose.Words.Word_64 is
   begin
      return Rose.Clock.Monotonic;
   end Read_Clock;

   ---------------
   -- Set_Timer --
   ---------------

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                 Timer.Set_Timer (Milliseconds, Signal);
   begin
      return Handle.Cap_Cap;
   end Set_Timer;

   ------------
   -- Sharer --
   ------------

   procedure Sharer (Argument : System.Address) is
      pragma Unreferenced (Argument);
   begin
      loop
         Rose.Threads.Hold_Switching;
         X := X + 1;

         --  Yield does nothing while switching is held, so no other
         --  thread sees X and Y apart.

         Rose.Threads.Yield;
         Y := Y + 1;
         Rose.Threads.Release_Switching;

         if X /= Y then
            Fail ("the shared state was seen half changed");
         end if;

         Shared_Rounds := Shared_Rounds + 1;
         Rose.Threads.Delay_For (100 * Millisecond);
         Check_Progress;
      end loop;
   exception
      when E : others =>
         Fail ("sharer raised " & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
   end Sharer;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
      Params : Rose.Invocation.Invocation_Record;
   begin
      --  The main thread waits for messages, which don't come, while the
      --  others run.

      loop
         Rose.Threads.Wait_Message (Params);
      end loop;
   end Start_Server;

end Thread_Holder;
