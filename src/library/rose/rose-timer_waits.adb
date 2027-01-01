with Rose.Capabilities;
with Rose.Invocation;
with Rose.Signals;
with Rose.System_Calls.Server;
with Rose.Threads;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Processes.Signalled;

package body Rose.Timer_Waits is

   use type Rose.Capabilities.Capability;

   Signal_Cap  : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   Receive_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The cap that the timer signals, and the cap for receiving the
   --  kernel's Signalled message, made by the first Wait.

   ----------
   -- Wait --
   ----------

   procedure Wait
     (Timer        : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
      Milliseconds : Rose.Words.Word)
   is
      use type Rose.Words.Word;
   begin
      if Signal_Cap = Rose.Capabilities.Null_Capability then
         Signal_Cap := Rose.System_Calls.Create_Signal_Cap (Wait_Bit);
         if Signal_Cap = Rose.Capabilities.Null_Capability then
            raise Program_Error with "no signal cap for the timer";
         end if;

         --  The kernel delivers signals only to a receive on any
         --  endpoint or on Signalled.Signal's.

         Receive_Cap :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Rose.System_Calls.Create_Endpoint_Capability,
              Rose.Interfaces.Processes.Signalled.Signal_Endpoint);
      end if;

      --  Without a Create_Endpoint cap there is nothing to receive the
      --  signal on, and the loop below would never end.

      if Receive_Cap = Rose.Capabilities.Null_Capability then
         raise Program_Error with "no endpoint cap for the timer";
      end if;

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                    Timer.Set_Timer (Milliseconds, Signal_Cap);
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         loop
            Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
            Rose.System_Calls.Receive_Words
              (Params,
               Natural (Rose.Invocation.Parameter_Word_Index'Last) + 1);
            Rose.System_Calls.Invoke_Capability (Params);

            --  A restore ends the wait, since the timer is a boot module
            --  and has lost this timer (#1378, #2440). The restore notice
            --  that the Restored bit carries is for the server, so it is
            --  given back, to come before anything else (#1077).

            if not Params.Control.Flags (Rose.Invocation.Error)
              and then Params.Control.Flags (Rose.Invocation.Send_Words)
              and then (Params.Data (0)
                          and 2 ** Rose.Signals.Restored_Signal) /= 0
            then
               Rose.Threads.Keep_Restored (Params);
            end if;

            exit when not Params.Control.Flags (Rose.Invocation.Error)
              and then Params.Control.Flags (Rose.Invocation.Send_Words)
              and then (Params.Data (0)
                          and (2 ** Wait_Bit
                               or 2 ** Rose.Signals.Restored_Signal)) /= 0;
         end loop;

         --  The timer forgets a timer that has fired, so the cap for
         --  destroying it is no use now (#503).

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;
   end Wait;

end Rose.Timer_Waits;
