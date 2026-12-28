with System.Storage_Elements;

with Rose.Account_Readings;
with Rose.Words;

with Rose.Kernel.Accounts;
with Rose.Kernel.Processes;

package body Rose.Kernel.Capabilities.Account is

   procedure Reply (Params : Rose.Invocation.Invocation_Access);
   --  Reply to the caller with nothing, and let it go on.

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      Account : constant Rose.Kernel.Accounts.Account_Reference :=
                  Rose.Kernel.Accounts.From_Object_Id (Cap.Payload);
      Pid     : constant Rose.Kernel.Processes.Process_Id :=
                  Rose.Kernel.Processes.Current_Process_Id;
   begin
      if not Rose.Kernel.Accounts.Is_Valid (Account) then
         Rose.Kernel.Processes.Return_Error
           (Params, Rose.Invocation.Invalid_Object);
         return;
      end if;

      case Cap.Header.Endpoint is
         when Rose.Account_Readings.Read_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
              or else System.Storage_Elements."<"
                (Params.Buffer_Length, Rose.Account_Readings.Reading_Bytes)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            if Params.Control.Flags (Rose.Invocation.Send_Words) then

               --  The trace, from the record that the word names (#2413).

               declare
                  Most    : constant := Rose.Account_Readings.Max_Trace_Pages
                                        * 4096;
                  --  More records than any trace holds.
                  First   : constant Natural :=
                              Natural (Rose.Words.Word'Min
                                         (Params.Data (0), Most));
                  Room    : constant Natural :=
                              Natural (System.Storage_Elements."/"
                                (Params.Buffer_Length,
                                 Rose.Account_Readings.Trace_Record_Bytes));
                  Copied  : Natural;
                  Written : Natural;
                  Dropped : Natural;
               begin
                  Rose.Kernel.Accounts.Read_Trace
                    (Account, First, Params.Buffer_Address, Room,
                     Copied, Written, Dropped);
                  Reply (Params);
                  Rose.Invocation.Send_Word
                    (Params.all, Rose.Words.Word (Copied));
                  Rose.Invocation.Send_Word
                    (Params.all, Rose.Words.Word (Written));
                  Rose.Invocation.Send_Word
                    (Params.all, Rose.Words.Word (Dropped));
               end;
            else
               declare
                  Reading : Rose.Account_Readings.Account_Reading
                    with Import, Address => Params.Buffer_Address;
               begin
                  Rose.Kernel.Accounts.Read (Account, Reading);
               end;
               Reply (Params);
            end if;

         when Rose.Account_Readings.Release_Endpoint =>
            Rose.Kernel.Accounts.Release (Account);
            Reply (Params);

         when Rose.Account_Readings.Charge_Endpoint =>
            Rose.Kernel.Processes.Charge_Account (Pid, Account);
            Reply (Params);

         when Rose.Account_Readings.Stop_Endpoint =>
            Rose.Kernel.Processes.Stop_Charging (Pid);
            Reply (Params);

         when others =>
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Invalid_Endpoint);
      end case;
   end Handle;

   -----------
   -- Reply --
   -----------

   procedure Reply (Params : Rose.Invocation.Invocation_Access) is
   begin
      Params.all :=
        (Control =>
           (Flags  => (Rose.Invocation.Reply => True, others => False),
            others => <>),
         others  => <>);
      Rose.Kernel.Processes.Set_Current_State
        (Rose.Kernel.Processes.Current_Process_Id,
         Rose.Kernel.Processes.Ready);
   end Reply;

end Rose.Kernel.Capabilities.Account;
