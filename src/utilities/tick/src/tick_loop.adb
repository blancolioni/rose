with Ada.Text_IO;

with Rose.Clock;
with Rose.Clock.Calendar;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Time.Timer.Client;

package body Tick_Loop is

   use type Rose.Capabilities.Capability;

   --  Tick waits for the timer's signal (ADR 0006), once a second.
   --  Rose.Server calls On_Timer for it, and Restored when the kernel
   --  says that tick has been restored.

   Timer_Bit : constant := 8;

   Context : Rose.Server.Server_Context;

   type Ticks_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Ticks_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Ticks_Object);
   --  The timer is a boot module, and starts again with no timers at
   --  every boot, so the one that was set is gone (#1378, #1379). Write
   --  the time now, and set the timer again.

   The_Ticks : aliased Ticks_Object;

   Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Timer_Signal : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Handle       : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The signal cap for the timer, and the cap that destroys the timer
   --  that is set, if any.

   Ended : Boolean := False;
   --  True once a write has failed.

   procedure Forget_Timer;
   --  Delete the cap for the timer that was set, if any. Only this
   --  process's copy goes: the timer forgets a timer that has fired
   --  (#503), and after a restore, the cap's identifier may name another
   --  process's timer, which Destroy would cancel.

   procedure On_Timer;
   --  Write the time, and set the timer again.

   procedure Set_Timer;
   --  Set the timer for the start of the next second.

   procedure Tick;
   --  Write the time now, and set the timer for the next second, or set
   --  Ended if the write fails.

   ------------------
   -- Forget_Timer --
   ------------------

   procedure Forget_Timer is
   begin
      if Handle /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Handle);
         Handle := Rose.Capabilities.Null_Capability;
      end if;
   end Forget_Timer;

   --------------
   -- On_Timer --
   --------------

   procedure On_Timer is
   begin
      if not Ended then
         Tick;
      end if;
   end On_Timer;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Ticks_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Ticks_Object) is
      pragma Unreferenced (Item);
   begin
      if not Ended then
         Tick;
      end if;
   end Restored;

   ---------
   -- Run --
   ---------

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Clock         : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Ticks'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Bit, On_Timer'Access);

      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Rose.Clock.Open (Clock);
      Rose.Interfaces.Time.Timer.Client.Open (Tick_Loop.Timer, Timer);

      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Bit);
      if Timer_Signal = Rose.Capabilities.Null_Capability then
         raise Program_Error with "tick can't make its signal cap";
      end if;

      Tick;

      while not Ended loop
         Rose.Server.Receive_Message (Context);
      end loop;

      --  The timer that is still set fires at nobody.

      Forget_Timer;
   end Run;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer is
      Now     : constant Rose.Clock.Calendar.Date_Time :=
                  Rose.Clock.Calendar.To_Date_Time (Rose.Clock.Realtime);
      Elapsed : constant Natural := Now.Nanosecond / 1_000_000;
      Control : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                  Timer.Set_Timer
                    (Rose.Words.Word (Natural'Max (1000 - Elapsed, 10)),
                     Timer_Signal);
   begin
      Handle := Control.Cap_Cap;
   end Set_Timer;

   ----------
   -- Tick --
   ----------

   procedure Tick is
      use Rose.Clock.Calendar;
      Now : constant Date_Time := To_Date_Time (Rose.Clock.Realtime);

      function Two (Value : Natural) return String
      is ((Character'Val (Character'Pos ('0') + Value / 10),
           Character'Val (Character'Pos ('0') + Value mod 10)));

   begin
      Forget_Timer;

      begin
         Ada.Text_IO.Put_Line
           (Two (Now.Hour) & ':' & Two (Now.Minute) & ':'
            & Two (Now.Second));
         Ada.Text_IO.Flush;
      exception
         when others =>
            Ended := True;
            return;
      end;

      Set_Timer;
   end Tick;

end Tick_Loop;
