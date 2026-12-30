with Rose.Trace_Flags;
with Rose.Kernel.Capabilities.Account;
with Rose.Kernel.Capabilities.Arch;
with Rose.Kernel.Capabilities.Boot;
with Rose.Kernel.Capabilities.Copy;
with Rose.Kernel.Capabilities.Endpoint;
with Rose.Kernel.Capabilities.Interrupt;
with Rose.Kernel.Capabilities.Kernel_Caps;
with Rose.Kernel.Capabilities.Meta;
with Rose.Kernel.Capabilities.Pages;
with Rose.Kernel.Capabilities.Page_Table;
with Rose.Kernel.Capabilities.Physical_Memory;
with Rose.Kernel.Capabilities.Processes;
with Rose.Kernel.Capabilities.Receive;
with Rose.Kernel.Capabilities.Reply;

with Rose.Words;
with Rose.Boot.Console;

with Rose.Kernel.Processes;
with Rose.Kernel.Processes.Debug;

with Rose.Kernel.Debug;

package body Rose.Kernel.Capabilities is

   use Rose.Capabilities.Layout;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      use type Rose.Objects.Endpoint_Index;
   begin
      case Cap.Header.Cap_Type is
         when Endpoint_Cap =>
            Rose.Kernel.Capabilities.Endpoint.Bind (Cap, Params);
         when Process_Cap =>
            if Cap.Header.Endpoint
              = Rose.Kernel.Capabilities.Processes.Process_Interface_Endpoint
            then
               Rose.Kernel.Capabilities.Processes.Bind (Cap, Params);
            else
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Invalid_Operation);
            end if;
         when others =>
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Invalid_Operation);
      end case;
   end Bind;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      package Handlers renames Rose.Kernel.Capabilities;
   begin
      if Rose.Kernel.Processes.Traces
        (Rose.Kernel.Processes.Current_Process_Id, Rose.Trace_Flags.Calls)
      then
         Rose.Kernel.Debug.Put_Call
           ("invoke", Cap, Params.all);
      end if;
      case Cap.Header.Cap_Type is
         when Account_Cap =>
            Handlers.Account.Handle (Cap, Params);
         when Arch_Cap =>
            Handlers.Arch.Handle (Cap, Params);
         when Boot_Cap =>
            Handlers.Boot.Handle (Cap, Params);
         when Copy_Cap =>
            Handlers.Copy.Handle (Cap, Params);
         when Endpoint_Cap =>
            Handlers.Endpoint.Handle (Cap, Params);
         when Interrupt_Cap =>
            Handlers.Interrupt.Handle (Cap, Params);
         when Kernel_Cap =>
            Handlers.Kernel_Caps.Handle (Cap, Params);
         when Meta_Cap =>
            Handlers.Meta.Handle (Cap, Params);
         when Page_Object_Cap =>
            Handlers.Pages.Handle (Cap, Params);
         when Page_Table_Cap =>
            Handlers.Page_Table.Handle (Cap, Params);
         when Physical_Memory_Cap =>
            Handlers.Physical_Memory.Handle (Cap, Params);
         when Process_Cap =>
            Handlers.Processes.Handle (Cap, Params);
         when Receive_Cap =>
            Handlers.Receive.Handle (Cap, Params);
         when Reply_Cap =>
            Handlers.Reply.Handle (Cap, Params);
         when others =>
            Rose.Boot.Console.Put
              ("kernel: pid ");
            Rose.Kernel.Processes.Debug.Put
              (Rose.Kernel.Processes.Current_Process_Id);
            Rose.Boot.Console.Put (": no handler for cap type: ");
            Rose.Boot.Console.Put
              (Rose.Words.Word_8
                 (Capability_Type'Pos (Cap.Header.Cap_Type)));
            Rose.Boot.Console.New_Line;
      end case;

   end Handle;

   -----------------
   -- Reply_Bound --
   -----------------

   procedure Reply_Bound
     (Params  : Rose.Invocation.Invocation_Access;
      Count   : Positive;
      Layouts : Bound_Caps;
      Found   : Bound_Flags)
   is
      use Rose.Invocation;
      use type Rose.Capabilities.Capability;
      Pid  : constant Rose.Kernel.Processes.Process_Id :=
               Rose.Kernel.Processes.Current_Process_Id;
      Last : constant Capability_Index := Capability_Index (Count - 1);
      Caps : Capability_Words :=
               (others => Rose.Capabilities.Null_Capability);
   begin
      for I in 0 .. Last loop
         if Found (I) then
            Caps (I) := Rose.Kernel.Processes.Create_Cap (Pid);

            if Caps (I) = Rose.Capabilities.Null_Capability then
               for J in 0 .. Last loop
                  if Caps (J) /= Rose.Capabilities.Null_Capability then
                     Rose.Kernel.Processes.Delete_Cap (Pid, Caps (J));
                  end if;
               end loop;
               Rose.Kernel.Processes.Return_Error
                 (Params, Out_Of_Capabilities);
               return;
            end if;
         end if;
      end loop;

      for I in 0 .. Last loop
         if Found (I) then
            Rose.Kernel.Processes.Set_Cap (Pid, Caps (I), Layouts (I));
         end if;
      end loop;

      Params.Control.Flags :=
        (Rose.Invocation.Reply => True, others => False);

      for I in 0 .. Last loop
         Send_Cap (Params.all, Caps (I));
      end loop;

      Rose.Kernel.Processes.Set_Current_State
        (Pid, Rose.Kernel.Processes.Ready);
   end Reply_Bound;

   -------------
   -- Sent_Id --
   -------------

   function Sent_Id
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Natural)
      return Rose.Objects.Endpoint_Id
   is
      use Rose.Invocation;
   begin
      return Rose.Objects.Endpoint_Id
        (Get_Object_Id
           (Params, Parameter_Word_Index (Index * Word_64_Words)));
   end Sent_Id;

end Rose.Kernel.Capabilities;
