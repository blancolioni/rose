with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Text_IO;

with Rose.Invocation;
with Rose.Threads;

package body Task_Holder is

   use type Ada.Real_Time.Time;

   Tick : constant Ada.Real_Time.Time_Span :=
            Ada.Real_Time.Milliseconds (100);

   Task_Stack_Size : constant := 16_384;

   Produced : Natural := 0;
   Consumed : Natural := 0;
   --  The numbers that the producer has put into the mailbox, and that
   --  the consumer has taken and checked.

   Failed           : Boolean := False;
   Reported_Start   : Boolean := False;
   Restored         : Boolean := False;
   Reported_Restore : Boolean := False;

   Restore_Produced : Natural := 0;
   Restore_Consumed : Natural := 0;
   --  Each task's count when the restore notice came.

   procedure Check_Progress;
   --  Say so when both tasks have run a few times, once at the start and
   --  once after a restore.

   procedure Fail (Message : String);

   procedure On_Restored;
   --  The restore notice: note each task's count.

   procedure Put (Text : String);

   Mailbox_Size : constant := 4;

   type Number_Array is array (1 .. Mailbox_Size) of Natural;

   protected Mailbox is

      entry Put_Number (Number : Natural);
      --  Wait while the mailbox is full, then add Number.

      entry Take_Number (Number : out Natural);
      --  Wait while the mailbox is empty, then take the oldest number.

   private
      Numbers : Number_Array := (others => 0);
      First   : Positive := 1;
      Count   : Natural := 0;
   end Mailbox;

   task type Consumer
     with Storage_Size => Task_Stack_Size
   is
      entry Hand_Over (Given : Natural);
      --  The producer's rendezvous: Given must be the one that the
      --  consumer has just taken from the mailbox.
   end Consumer;

   type Consumer_Access is access Consumer;

   The_Consumer : Consumer_Access;

   task type Producer
     with Storage_Size => Task_Stack_Size;

   type Producer_Access is access Producer;

   -------------
   -- Mailbox --
   -------------

   protected body Mailbox is

      ----------------
      -- Put_Number --
      ----------------

      entry Put_Number (Number : Natural) when Count < Mailbox_Size is
      begin
         Numbers ((First - 1 + Count) mod Mailbox_Size + 1) := Number;
         Count := Count + 1;
      end Put_Number;

      -----------------
      -- Take_Number --
      -----------------

      entry Take_Number (Number : out Natural) when Count > 0 is
      begin
         Number := Numbers (First);
         First := First mod Mailbox_Size + 1;
         Count := Count - 1;
      end Take_Number;

   end Mailbox;

   --------------
   -- Consumer --
   --------------

   task body Consumer is
      Number : Natural;
      Last   : Natural := 0;
   begin
      loop
         Mailbox.Take_Number (Number);
         if Number /= Last + 1 then
            Fail ("the mailbox's numbers came out of order");
         end if;
         Last := Number;

         accept Hand_Over (Given : Natural) do
            if Given /= Last then
               Fail ("the rendezvous didn't match the mailbox");
            end if;
         end Hand_Over;

         Consumed := Consumed + 1;
         Check_Progress;
      end loop;
   exception
      when E : others =>
         Fail ("the consumer raised "
               & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
   end Consumer;

   --------------
   -- Producer --
   --------------

   task body Producer is
      Next   : Ada.Real_Time.Time := Ada.Real_Time.Clock;
      Number : Natural := 0;
   begin
      loop
         Next := Next + Tick;

         --  The clock goes on while the system is down (ADR 0020), so
         --  after a restore the next tick is long past: start again from
         --  now, rather than run through the ticks that were missed.

         if Next < Ada.Real_Time.Clock then
            Next := Ada.Real_Time.Clock + Tick;
         end if;

         delay until Next;
         Number := Number + 1;
         Mailbox.Put_Number (Number);
         The_Consumer.Hand_Over (Number);
         Produced := Produced + 1;
         Check_Progress;
      end loop;
   exception
      when E : others =>
         Fail ("the producer raised "
               & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
   end Producer;

   --------------------
   -- Check_Progress --
   --------------------

   procedure Check_Progress is
   begin
      if Failed then
         return;
      end if;

      if not Reported_Start
        and then Produced >= 3
        and then Consumed >= 3
      then
         Reported_Start := True;
         Put ("running two tasks: ok");
      end if;

      if Restored
        and then not Reported_Restore
        and then Produced >= Restore_Produced + 3
        and then Consumed >= Restore_Consumed + 3
      then
         Reported_Restore := True;
         Put ("restored: the tasks carried on: ok");
      end if;
   end Check_Progress;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
      Rose.Threads.Set_Restored_Handler (On_Restored'Access);

      --  The producer names the consumer, so the consumer comes first.

      The_Consumer := new Consumer;

      declare
         The_Producer : constant Producer_Access := new Producer;
         pragma Unreferenced (The_Producer);
      begin
         null;
      end;
   exception
      when E : others =>
         Fail ("the tasks weren't created: "
               & Ada.Exceptions.Exception_Name (E)
               & ": " & Ada.Exceptions.Exception_Message (E));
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
      Restore_Produced := Produced;
      Restore_Consumed := Consumed;
   end On_Restored;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Ada.Text_IO.Put_Line ("hold_tasks: " & Text);
   end Put;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
      Params : Rose.Invocation.Invocation_Record;
   begin
      --  The environment task waits for messages, which don't come, while
      --  the others run, and the restore notice reaches On_Restored.

      loop
         Rose.Threads.Wait_Message (Params);
      end loop;
   end Start_Server;

end Task_Holder;
