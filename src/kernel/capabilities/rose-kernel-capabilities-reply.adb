with Rose.Trace_Flags;
with Rose.Boot.Console;

with Rose.Kernel.Processes;
with Rose.Kernel.Processes.Debug;

package body Rose.Kernel.Capabilities.Reply is

   use type Rose.Kernel.Processes.Process_Id;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      From_Pid : constant Rose.Kernel.Processes.Process_Id :=
                   Rose.Kernel.Processes.Current_Process_Id;
      To_Pid   : constant Rose.Kernel.Processes.Process_Id :=
                   Rose.Kernel.Processes.To_Process_Id
                     (Rose.Capabilities.Layout.Object_Of (Cap));
      Number   : constant Rose.Objects.Call_Number :=
                   Rose.Capabilities.Layout.Call_Of (Cap);
   begin

      --  Replying ends the serving, whatever becomes of the reply (ADR
      --  0081, section 3; #2364).

      Rose.Kernel.Processes.Stop_Serving (From_Pid);

      --  A reply to a caller that has gone, or to a call that its caller
      --  has gone on from, is dropped, and the server sees success, as it
      --  would if the caller had been given it (#1076). Nothing is
      --  unmapped for it: the server's slots for the caller may be its
      --  next call's. Slots held for the call it answers were freed when
      --  the reply cap was deleted, before this.

      if To_Pid = Rose.Kernel.Processes.Null_Process_Id then
         null;

      --  The reply to an open call is held until its caller receives
      --  (#1068).

      elsif Rose.Kernel.Processes.Is_Open_Call (To_Pid, Number) then
         Rose.Kernel.Processes.Unmap_Invocation_Buffer
           (From_Pid, To_Pid, Number);
         Rose.Kernel.Processes.Hold_Reply
           (From_Pid, To_Pid, Number, Params.all);
      elsif not Rose.Kernel.Processes.Is_Current_Call (To_Pid, Number) then
         null;
      elsif not Rose.Kernel.Processes.Is_Blocked_On_Reply (To_Pid) then
         Rose.Boot.Console.Put ("reply-cap: ");
         Rose.Kernel.Processes.Debug.Put (From_Pid);
         Rose.Boot.Console.Put (" -> ");
         Rose.Kernel.Processes.Debug.Put (To_Pid);
         Rose.Boot.Console.Put (": receiver is not waiting for reply");
         Rose.Boot.Console.New_Line;
      else
         if Rose.Kernel.Processes.Traces
           (From_Pid, Rose.Trace_Flags.Replies)
         then
            Rose.Kernel.Processes.Debug.Put (From_Pid);
            Rose.Boot.Console.Put (": reply to ");
            Rose.Kernel.Processes.Debug.Put (To_Pid);
            Rose.Boot.Console.New_Line;
         end if;

         if (Rose.Kernel.Processes.Traces
               (From_Pid, Rose.Trace_Flags.Events)
             or else Rose.Kernel.Processes.Traces
               (To_Pid, Rose.Trace_Flags.Events))
           and then Rose.Kernel.Processes.Is_Command (From_Pid)
         then
            Rose.Kernel.Processes.Debug.Put (From_Pid);
            Rose.Boot.Console.Put (": trace: reply to ");
            Rose.Kernel.Processes.Debug.Put (To_Pid);
            Rose.Boot.Console.New_Line;
         end if;
         Rose.Kernel.Processes.Unmap_Invocation_Buffer
           (From_Pid, To_Pid, Number);
         Rose.Kernel.Processes.Send_Reply
           (From_Pid, To_Pid, Number, Params.all);
      end if;
   end Handle;

end Rose.Kernel.Capabilities.Reply;
