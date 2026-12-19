with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls.Server;

with Rose.Interfaces.Processes.Signalled;

package body Restore.Timer is

   use type Rose.Capabilities.Capability;

   Timer_Signal_Bit   : constant := 8;
   Timer_Signal_Cap   : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
   Receive_Signal_Cap : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
   --  The signal cap that the timer invokes (#1073), and the cap for
   --  receiving the kernel's Signalled message, made the first time Wait
   --  is called.

   ---------------
   -- Has_Timer --
   ---------------

   function Has_Timer return Boolean is
   begin
      return Timer_Cap /= Rose.Capabilities.Null_Capability
        and then Create_Signal_Cap /= Rose.Capabilities.Null_Capability;
   end Has_Timer;

   ----------
   -- Wait --
   ----------

   procedure Wait (Milliseconds : Rose.Words.Word) is
      use type Rose.Words.Word;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Receive_Signal_Cap = Rose.Capabilities.Null_Capability then
         Timer_Signal_Cap :=
           Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);

         --  The kernel delivers signals only to a receive on any
         --  endpoint or on Signalled.Signal's.

         Receive_Signal_Cap :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Create_Cap  => Create_Endpoint_Cap,
              Endpoint_Id => Rose.Interfaces.Processes.Signalled
                               .Signal_Endpoint,
              Identifier  => Rose.Objects.Capability_Identifier'(0));
      end if;

      --  The timer's Set_Timer returns a cap for cancelling the timer,
      --  which isn't needed: it is deleted at once.

      Rose.System_Calls.Initialize_Send (Params, Timer_Cap);
      Rose.System_Calls.Send_Word (Params, Milliseconds);
      Rose.System_Calls.Send_Cap (Params, Timer_Signal_Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Rose.System_Calls.Delete_Cap (Params.Caps (0));
      end if;

      loop
         Rose.System_Calls.Initialize_Receive (Params, Receive_Signal_Cap);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         exit when not Params.Control.Flags (Rose.Invocation.Error)
           and then Params.Control.Flags (Rose.Invocation.Send_Words)
           and then (Params.Data (0) and 2 ** Timer_Signal_Bit) /= 0;
      end loop;
   end Wait;

end Restore.Timer;
