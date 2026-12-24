with Ada.Exceptions;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Invocation;
with Rose.System_Calls.Server;
with Rose.Threads;
with Rose.Words;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Open_Hold.Client;

package body Thread_Holder is

   use type Rose.Capabilities.Capability;
   use type Rose.Threads.Thread_Id;
   use type Rose.Words.Word_64;

   Millisecond : constant := 1_000_000;

   Stack_Size : constant := 16_384;

   Caller_Stack   : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;
   Answerer_Stack : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;
   Sharer_Stack   : System.Storage_Elements.Storage_Array (1 .. Stack_Size)
     with Alignment => 16;

   Caller_Buffer   : System.Storage_Elements.Storage_Array
     (1 .. Rose.Threads.Buffer_Size)
     with Alignment => Rose.Threads.Buffer_Size;
   Answerer_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Threads.Buffer_Size)
     with Alignment => Rose.Threads.Buffer_Size;
   Sharer_Buffer   : System.Storage_Elements.Storage_Array
     (1 .. Rose.Threads.Buffer_Size)
     with Alignment => Rose.Threads.Buffer_Size;
   --  Each thread's invocation buffer (#2115).

   Held : Rose.Interfaces.Open_Hold.Client.Open_Hold_Client;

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

   procedure Sharer (Argument : System.Address);
   --  Change X and Y with switching held, and check them, again and
   --  again, with a delay statement between, which waits through
   --  Ada.Calendar.Delays and Rose.Threads (#363).

   --------------
   -- Answerer --
   --------------

   procedure Answerer (Argument : System.Address) is
      pragma Unreferenced (Argument);
   begin
      loop
         Rose.Threads.Delay_For (300 * Millisecond);
         Rounds := Rounds + 1;

         --  A call to a kernel cap, which answers at once, goes through
         --  the scheduler too, and comes back at once (#363).

         declare
            Cap : constant Rose.Capabilities.Capability :=
                    Rose.System_Calls.Server.Create_Receive_Cap
                      (Rose.System_Calls.Create_Endpoint_Capability);
         begin
            if Cap = Rose.Capabilities.Null_Capability then
               Fail ("a kernel cap didn't answer");
            else
               Rose.System_Calls.Delete_Cap (Cap);
            end if;
         end;

         Held.Answer (Rounds);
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
      Errors : Natural := 0;
      --  The calls in a row that ended with an error.
   begin
      loop

         --  The generated client's call goes through the scheduler, so
         --  the other threads run while it waits (#363).

         declare
            Value : Natural;
         begin
            Value := Held.Wait;
            Errors := 0;
            if Value <= Last_Value then
               Fail ("Wait's answers came out of order");
            end if;
            Last_Value := Value;
            Replies := Replies + 1;
         exception

            --  A restore ends a call that nothing restored can answer
            --  (#1068), with Restarted; Held is restored, so its calls go
            --  on, but the call is made again if it ends anyway.

            when Rose.Interfaces.Objects.Invocation_Error =>
               Errors := Errors + 1;
               if Errors > 3 then
                  Fail ("the call to Wait failed");
               end if;
               Rose.Threads.Delay_For (100 * Millisecond);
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

   procedure Create_Server (Held : Rose.Capabilities.Capability) is
      Created : Rose.Threads.Thread_Id;
   begin
      Rose.Interfaces.Open_Hold.Client.Open (Thread_Holder.Held, Held);

      Rose.Threads.Set_Restored_Handler (On_Restored'Access);

      Created := Rose.Threads.Create
        (Caller'Access, System.Null_Address,
         Caller_Stack'Address, Stack_Size, Caller_Buffer'Address);
      if Created /= Rose.Threads.Null_Thread then
         Created := Rose.Threads.Create
           (Answerer'Access, System.Null_Address,
            Answerer_Stack'Address, Stack_Size, Answerer_Buffer'Address);
      end if;
      if Created /= Rose.Threads.Null_Thread then
         Created := Rose.Threads.Create
           (Sharer'Access, System.Null_Address,
            Sharer_Stack'Address, Stack_Size, Sharer_Buffer'Address);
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
         delay 0.1;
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
