with Ada.Text_IO;

with Rose.Server;
with Rose.System_Calls;
with Rose.Timer_Waits;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

package body Timer_Holder is

   use type Rose.Capabilities.Capability;

   Interval : constant := 2_000;
   --  Milliseconds from one expiry to the next.

   Long_Wait : constant := 86_400_000;
   --  A day, in milliseconds: longer than any test runs, so that a
   --  checkpoint is taken while the wait goes on, and it ends only at a
   --  restore (#2440).

   Timer_Bit : constant := 9;
   --  Rose.Timer_Waits has bit 8.

   Context : Rose.Server.Server_Context;

   type Holder_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Holder_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Holder_Object);

   The_Holder : aliased Holder_Object;

   Timer      : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Signal_Cap : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   Handle     : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   --  The timer, the signal cap that it invokes, and the cap that
   --  destroys the timer that is set.

   Waiting : Boolean := False;
   --  True from a restore until the next expiry.

   procedure On_Timer;
   --  The timer fired: if the process has been restored since the last
   --  expiry, say so. Then wait for a day in Rose.Timer_Waits, which a
   --  restore ends, and say that it did.

   procedure Set_Timer;
   --  Set the timer for Interval milliseconds from now.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Bit, On_Timer'Access);

      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Signal_Cap := Rose.System_Calls.Create_Signal_Cap (Timer_Bit);
      if Signal_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put_Line ("hold_timer: FAIL: no signal cap");
         return;
      end if;

      Rose.Interfaces.Time.Timer.Client.Open (Timer_Holder.Timer, Timer);

      begin
         Set_Timer;
      exception
         when others =>
            Ada.Text_IO.Put_Line ("hold_timer: FAIL: the timer wasn't set");
            return;
      end;

      Ada.Text_IO.Put_Line ("hold_timer: holding a timer");
   end Create_Server;

   --------------
   -- On_Timer --
   --------------

   procedure On_Timer is
   begin

      --  The timer forgets a timer that has fired, so the cap that would
      --  destroy it is no use now (#503).

      if Handle /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Handle);
         Handle := Rose.Capabilities.Null_Capability;
      end if;

      if Waiting then
         Waiting := False;
         Ada.Text_IO.Put_Line
           ("hold_timer: restored: the timer fired after the restore");
      end if;

      --  Wait in Rose.Timer_Waits, on a receive on Signal's endpoint
      --  alone, as usb-uhci waits in a transfer. The timer loses this
      --  timer at a restore, and the restore notice can't reach this
      --  receive, so only the kernel's Restored bit ends the wait
      --  (#2440). Restored then sets the timer again, and On_Timer
      --  comes back here.

      Rose.Timer_Waits.Wait (Timer, Long_Wait);
      Ada.Text_IO.Put_Line
        ("hold_timer: restored: a wait for the timer ended at the restore");
   end On_Timer;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
   begin

      --  The timer is a boot module, and starts again with no timers at
      --  every boot, so the one that was set when the checkpoint was
      --  taken is gone. Set it again, as every persistent client of the
      --  timer has to until it is handed over to a persistent process
      --  (#1378, #1379). Delete the old cap rather than destroy the
      --  timer: its identifier may now name another process's timer.

      if Handle /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Handle);
         Handle := Rose.Capabilities.Null_Capability;
      end if;

      Waiting := True;
      Set_Timer;
   end Restored;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer is
      Control : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                  Timer.Set_Timer (Interval, Signal_Cap);
   begin
      Handle := Control.Cap_Cap;
   end Set_Timer;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Timer_Holder;
