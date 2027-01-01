with Rose.Kernel.Checkpoint;
with Rose.Kernel.Interrupts;
with Rose.Kernel.Processes;

package body Rose.Kernel.Capabilities.Receive is

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      use type Rose.Kernel.Processes.Process_Id;
      Receiver_Id : constant Rose.Kernel.Processes.Process_Id :=
                      Rose.Kernel.Processes.Current_Process_Id;
   begin

      --  A process that receives again serves no one until a call
      --  arrives (ADR 0081, section 3; #2364).

      Rose.Kernel.Processes.Stop_Serving (Receiver_Id);

      --  A receive with the status Pausable is Wait_Reply: it waits for
      --  the reply to the process's paused call, or for a signal, and
      --  takes nothing else (ADR 0006, section 5; #2482).

      if Rose.Invocation."="
        (Rose.Invocation.Status (Params.all), Rose.Invocation.Pausable)
      then
         if not Rose.Kernel.Processes.Has_Paused_Call (Receiver_Id) then
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Request_Error);
         else
            Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);
            Rose.Kernel.Processes.Wait_Paused (Receiver_Id);
            Rose.Kernel.Processes.Get_Current_Invocation
              (Receiver_Id, Params.all);
         end if;
      elsif Rose.Kernel.Processes.Has_Pending_Memory_Request (Receiver_Id)
      then
         Rose.Kernel.Processes.Send_Pending_Memory_Request;
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      elsif Rose.Kernel.Processes.Has_Pending_Signals
        (Receiver_Id, Cap.Header.Endpoint)
      then

         --  Signals arrive as a message from the kernel does, before any
         --  other message: the process blocks in its receive, the signals
         --  are sent to it, and the receive returns them. The Restored
         --  bit is the restore notice (ADR 0006, sections 5 and 7).

         Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);
         Rose.Kernel.Processes.Send_Signals (Receiver_Id);
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      elsif Rose.Kernel.Checkpoint.Has_Log_Notice
        (Receiver_Id, Cap.Header.Endpoint)
      then

         --  A checkpoint started or ended while the log was busy, so it
         --  is told now, before any caller that waits for it (#1013).

         Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);
         Rose.Kernel.Checkpoint.Send_Log_Notice;
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      elsif Rose.Kernel.Processes.Has_Held_Reply
        (Receiver_Id, Cap.Header.Endpoint)
      then
         --  The reply to an open call, held by the kernel, comes before
         --  any other message (#1068).
         Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);
         Rose.Kernel.Processes.Send_Held_Reply (Receiver_Id);
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      elsif Rose.Kernel.Interrupts.Has_Undelivered
        (Rose.Kernel.Processes.To_Object_Id (Receiver_Id),
         Cap.Header.Endpoint)
      then

         --  An interrupt that arrived while the process was busy waits
         --  with its handler, one for each line, and arrives as a
         --  message from the kernel does (#2016).

         Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);
         Rose.Kernel.Interrupts.Send_Undelivered
           (Rose.Kernel.Processes.To_Object_Id (Receiver_Id),
            Cap.Header.Endpoint);
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      elsif Rose.Kernel.Processes.Has_Queued_Message
        (Receiver_Id, Cap.Header.Endpoint)
      then
         --  Send_Cap looks in the receiver's current invocation to see
         --  whether it expects a buffer (#2).

         Rose.Kernel.Processes.Set_Current_Invocation (Params.all);
         Rose.Kernel.Processes.Send_Queued_Message (Receiver_Id);
         Rose.Kernel.Processes.Get_Current_Invocation
           (Receiver_Id, Params.all);
      else

         --  Next_Blocked_Sender looks in the receiver's current invocation
         --  to see whether it expects a buffer, as Send_Cap does (#2), to
         --  fail a call that it has no shared slots for (#1910).

         Rose.Kernel.Processes.Set_Current_Invocation (Params.all);

         declare
            Next_Sender : constant Rose.Kernel.Processes.Process_Id :=
                            Rose.Kernel.Processes.Next_Blocked_Sender
                              (Receiver_Id, Cap.Header.Endpoint);
         begin
            if Next_Sender = Rose.Kernel.Processes.Null_Process_Id then
               if Params.Control.Flags (Rose.Invocation.Block) then
                  Rose.Kernel.Processes.Receive (Receiver_Id, Params.all);

                  --  A checkpoint may be waiting for mem to receive
                  --  (#1174).

                  Rose.Kernel.Processes.Memory_Receiving (Receiver_Id);
               else
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Request_Would_Block);
               end if;
            else
               Rose.Kernel.Processes.Unblock_And_Send
                 (From_Process_Id => Next_Sender,
                  To_Process_Id   => Receiver_Id,
                  Receiver_Params => Params);
            end if;
         end;
      end if;
   end Handle;

end Rose.Kernel.Capabilities.Receive;
