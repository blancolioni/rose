with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Clock;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Time.Timer.Client;

with Tests.Registry;

package body Tests.Timers is

   use Rose.Words;
   use type Rose.Capabilities.Capability;

   Tick : constant Word_64 := 10_000_000;
   --  Nanoseconds in a tick, near enough. The timer counts in ticks, and
   --  a timer can fire up to a tick before its time in milliseconds.

   --  Each timer signals its own bit (#1073). Bits 9 to 11 are the
   --  signal and bank tests'.

   subtype Timer_Bit is Rose.Server.Signal_Bit range 12 .. 16;

   Late_Bit      : constant Timer_Bit := 12;
   Early_Bit     : constant Timer_Bit := 13;
   Destroyed_Bit : constant Timer_Bit := 14;
   Due_Bit       : constant Timer_Bit := 15;
   Busy_Bit      : constant Timer_Bit := 16;

   Late_Time      : constant Word_64 := 400;
   Early_Time     : constant Word_64 := 150;
   Destroyed_Time : constant Word_64 := 50;
   Busy_Time      : constant Word_64 := 50;
   Busy_For       : constant Word_64 := 200;
   --  Milliseconds.

   No_Bit : constant Natural := 0;

   Max_Fired : constant := 8;
   Fired      : array (1 .. Max_Fired) of Natural := (others => No_Bit);
   Fired_At   : array (1 .. Max_Fired) of Word_64 := (others => 0);
   Fired_Last : Natural := 0;
   Read_Last  : Natural := 0;
   --  The bits that were signalled, in the order Rose.Server called
   --  their handlers, and when. Wait returns them one at a time.

   procedure Record_Fired (Bit : Timer_Bit);

   procedure On_Late;
   procedure On_Early;
   procedure On_Destroyed;
   procedure On_Due;
   procedure On_Busy;

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": ");
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

   -------------
   -- On_Busy --
   -------------

   procedure On_Busy is
   begin
      Record_Fired (Busy_Bit);
   end On_Busy;

   ------------------
   -- On_Destroyed --
   ------------------

   procedure On_Destroyed is
   begin
      Record_Fired (Destroyed_Bit);
   end On_Destroyed;

   ------------
   -- On_Due --
   ------------

   procedure On_Due is
   begin
      Record_Fired (Due_Bit);
   end On_Due;

   --------------
   -- On_Early --
   --------------

   procedure On_Early is
   begin
      Record_Fired (Early_Bit);
   end On_Early;

   -------------
   -- On_Late --
   -------------

   procedure On_Late is
   begin
      Record_Fired (Late_Bit);
   end On_Late;

   ------------------
   -- Record_Fired --
   ------------------

   procedure Record_Fired (Bit : Timer_Bit) is
   begin
      if Fired_Last < Max_Fired then
         Fired_Last := Fired_Last + 1;
         Fired (Fired_Last) := Bit;
         Fired_At (Fired_Last) := Rose.Clock.Monotonic;
      end if;
   end Record_Fired;

   ----------------
   -- Timer_Test --
   ----------------

   function Timer_Test return Boolean is
      Timer   : Rose.Interfaces.Time.Timer.Client.Timer_Client;
      Context : Rose.Server.Server_Context;
      Start   : Word_64;
      Sent    : array (Timer_Bit) of Rose.Capabilities.Capability :=
                  (others => Rose.Capabilities.Null_Capability);

      procedure Wait
        (Bit     : out Natural;
         Elapsed : out Word_64);
      --  The next timer to fire: its bit, and the nanoseconds from Start
      --  to its signal's arrival. A receive can bring more than one bit.

      function Too_Soon
        (Elapsed      : Word_64;
         Milliseconds : Word_64)
         return Boolean
      is (Elapsed + 2 * Tick < Milliseconds * 1_000_000);
      --  True if a timer of Milliseconds fired at Elapsed, more than the
      --  timer's rounding before its time.

      procedure Delete_Caps;
      --  Delete the signal caps the test made.

      -----------------
      -- Delete_Caps --
      -----------------

      procedure Delete_Caps is
      begin
         for Cap of Sent loop
            Rose.System_Calls.Delete_Cap (Cap);
         end loop;
      end Delete_Caps;

      ----------
      -- Wait --
      ----------

      procedure Wait
        (Bit     : out Natural;
         Elapsed : out Word_64)
      is
      begin
         while Read_Last = Fired_Last loop
            Rose.Server.Receive_Message (Context);
         end loop;
         Read_Last := Read_Last + 1;
         Bit := Fired (Read_Last);
         Elapsed := Fired_At (Read_Last) - Start;
      end Wait;

      Bit        : Natural;
      Elapsed    : Word_64;
      Late_First : Boolean := False;
      --  Whether the late timer came before the due one (#2455).

   begin
      Ada.Text_IO.Put ("Timer test");

      if Tests.Registry.Timer = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no timer)");
         return True;
      elsif Tests.Registry.Clock = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no clock)");
         return True;
      elsif Rose.System_Calls.Create_Signal_Capability
        = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no Create_Signal cap)");
         return True;
      end if;

      Rose.Clock.Open (Tests.Registry.Clock);
      Rose.Interfaces.Time.Timer.Client.Open (Timer, Tests.Registry.Timer);

      for B in Sent'Range loop
         Sent (B) := Rose.System_Calls.Create_Signal_Cap (B);
         if Sent (B) = Rose.Capabilities.Null_Capability then
            Delete_Caps;
            return Fail ("no signal cap");
         end if;
      end loop;

      Rose.Server.Set_Signal_Handler (Context, Late_Bit, On_Late'Access);
      Rose.Server.Set_Signal_Handler (Context, Early_Bit, On_Early'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Destroyed_Bit, On_Destroyed'Access);
      Rose.Server.Set_Signal_Handler (Context, Due_Bit, On_Due'Access);
      Rose.Server.Set_Signal_Handler (Context, Busy_Bit, On_Busy'Access);

      Start := Rose.Clock.Monotonic;

      --  The early timer comes before the late one, which the timer told
      --  the kernel about first. The destroyed one comes before both, so
      --  the kernel's timeout for it arrives with no timer due: before
      --  #1014, that fired the early timer about 100 ms early.

      declare
         Late      : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                       Timer.Set_Timer (Word (Late_Time), Sent (Late_Bit))
           with Unreferenced;
         Early     : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                       Timer.Set_Timer (Word (Early_Time), Sent (Early_Bit))
           with Unreferenced;
         Destroyed : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                       Timer.Set_Timer
                         (Word (Destroyed_Time), Sent (Destroyed_Bit));
      begin
         Destroyed.Destroy;
      end;

      Wait (Bit, Elapsed);
      if Bit /= Early_Bit then
         Delete_Caps;
         return Fail ("the early timer didn't fire first");
      elsif Too_Soon (Elapsed, Early_Time) then
         Delete_Caps;
         return Fail ("the early timer fired too soon");
      end if;

      --  A timer of no time is due as it is set. Before #1014, the timer
      --  asked the kernel for a timeout of no ticks, which never comes,
      --  and no timer fired again.

      declare
         Due : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                 Timer.Set_Timer (0, Sent (Due_Bit))
           with Unreferenced;
         Set_At : constant Word_64 := Rose.Clock.Monotonic - Start;
      begin
         Wait (Bit, Elapsed);

         --  A stall of the test, such as a checkpoint, can let the late
         --  timer's time pass before the due timer fires, and then the
         --  late timer can come first (#2455). It is taken if its time
         --  has passed, and the due timer must come next.

         if Bit = Late_Bit and then not Too_Soon (Elapsed, Late_Time) then
            Late_First := True;
            Wait (Bit, Elapsed);
         end if;

         if Bit /= Due_Bit then
            Delete_Caps;
            return Fail ("the timer that was due didn't fire next");

         --  If the late timer wasn't due yet when the due one was set,
         --  the stall came after the set, and held up the due timer too.

         elsif (not Late_First or else Set_At >= Late_Time * 1_000_000)
           and then Elapsed - Set_At > 10 * Tick
         then
            Delete_Caps;
            return Fail ("the timer that was due was late");
         end if;
      end;

      if not Late_First then
         Wait (Bit, Elapsed);

         if Bit /= Late_Bit then
            Delete_Caps;
            return Fail ("the late timer didn't fire last");
         elsif Too_Soon (Elapsed, Late_Time) then
            Delete_Caps;
            return Fail ("the late timer fired too soon");
         end if;
      end if;

      --  A timer that fires while the test is busy, calling the clock and
      --  not receiving, is still there at its next receive. Before
      --  #1073, the timer's send found nobody receiving, and was lost.

      declare
         Busy  : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                   Timer.Set_Timer (Word (Busy_Time), Sent (Busy_Bit))
           with Unreferenced;
         Until_Time : constant Word_64 :=
                        Rose.Clock.Monotonic + Busy_For * 1_000_000;
      begin
         while Rose.Clock.Monotonic < Until_Time loop
            null;
         end loop;

         Wait (Bit, Elapsed);
      end;

      Delete_Caps;

      if Bit /= Busy_Bit then
         return Fail ("the timer that fired during a call was lost");
      end if;

      return True;
   end Timer_Test;

end Tests.Timers;
