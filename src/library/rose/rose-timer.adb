with Rose.Interfaces.Objects;
with Rose.Interfaces.Time.Timer.Client;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.Threads;
with Rose.Words;

package body Rose.Timer is

   Service : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Opened  : Boolean := False;

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Set a timer of Milliseconds that invokes Signal, for Rose.Threads,
   --  which has no client of its own. It makes the call itself, rather
   --  than through the client's Set_Timer, whose result is class-wide:
   --  see Rose.Threads.Timer_Setter (#2261).

   -------------
   -- Is_Open --
   -------------

   function Is_Open return Boolean is
   begin
      return Opened;
   end Is_Open;

   ----------
   -- Open --
   ----------

   procedure Open (Timer : Rose.Capabilities.Capability) is
   begin
      Rose.Interfaces.Time.Timer.Client.Open (Service, Timer);
      Opened := True;
      Rose.Threads.Use_Timer (Set_Timer'Access);
   end Open;

   ---------------
   -- Set_Timer --
   ---------------

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
      Cap    : constant Rose.Capabilities.Capability :=
                 Rose.Interfaces.Time.Timer.Client.Get_Set_Timer_Cap
                   (Service);
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "Time.Timer.Set_Timer: no such operation";
      end if;

      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Send_Word (Params, Milliseconds);
      Rose.System_Calls.Send_Cap (Params, Signal);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "Time.Timer.Set_Timer failed";
      end if;

      return Rose.Invocation.Sent_Cap (Params, 0);
   end Set_Timer;

end Rose.Timer;
