with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Server;
with Rose.Signals;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Processes.Interrupt_Probe.Server;

package body Probe_Server is

   use type Rose.Capabilities.Capability;
   use type System.Storage_Elements.Storage_Element;

   --  The object and the context are the package's, at library level, as
   --  the server keeps access values to them.

   Context : Rose.Server.Server_Context;

   Handling    : Boolean := False;
   --  The probe has registered its Terminate handler.

   Terminating : Boolean := False;
   --  The handler has run.

   Done        : Boolean := False;
   --  The probe has said that it is terminating, and stops serving.

   Probe_Fill : constant := 16#50#;
   Reply_Fill : constant := 16#AA#;

   Buffer : System.Storage_Elements.Storage_Array (1 .. 256) :=
              (others => Probe_Fill)
     with Alignment => 4096;
   --  The buffer that the probe lends the server it calls. It starts a
   --  page, as the kernel gives the server the address of the buffer's
   --  first page, not of the buffer within it.

   Pending_Server : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The server that Call_Server asked the probe to call, once it has
   --  replied.

   Handling_Interrupt : Boolean := False;
   --  The probe has registered its Interrupt handler.

   Last_Error : Rose.Words.Word_32 := 0;
   --  What the last call to a server returned (Outcome).

   Interrupts : Rose.Words.Word_32 := 0;
   --  How many times the Interrupt handler has run.

   procedure On_Terminate;
   --  The handler of Terminate.

   procedure On_Interrupt;
   --  The handler of Interrupt.

   procedure Call_Pending_Server;
   --  Call Pending_Server with Buffer, wait for the reply, and record
   --  what the call returned.

   type Probe_Object is
     limited new Rose.Interfaces.Processes.Interrupt_Probe.Server
       .Interrupt_Probe_Interface
   with null record;

   overriding function Interrupt_Probe_Cap
     (Item : in out Probe_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Interrupt_Probe.Server.Cap_Of
         (Context, Item));

   overriding function Named_Cap
     (Item : in out Probe_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Interrupt_Probe.Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Interrupt_Probe.Named_Interface));

   overriding function Name (Item : in out Probe_Object) return String;

   overriding procedure Call_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Handle : Boolean);

   overriding function Outcome
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Last_Error);

   overriding function Buffer_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32;

   overriding function Interrupt_Count
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is (Interrupts);

   Probe : aliased Probe_Object;

   ------------------
   -- Buffer_State --
   ------------------

   overriding function Buffer_State
     (Item : in out Probe_Object)
      return Rose.Words.Word_32
   is
      pragma Unreferenced (Item);
   begin
      if (for all Byte of Buffer => Byte = Probe_Fill) then
         return 0;
      elsif (for all Byte of Buffer => Byte = Reply_Fill) then
         return 1;
      else
         return 2;
      end if;
   end Buffer_State;

   -------------------------
   -- Call_Pending_Server --
   -------------------------

   procedure Call_Pending_Server is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Buffer := (others => Probe_Fill);
      Rose.System_Calls.Initialize_Send (Params, Pending_Server);
      Rose.System_Calls.Send_Buffer
        (Params, Buffer'Length, Buffer'Address, Writable => True);
      Rose.System_Calls.Invoke_Capability (Params);

      Last_Error :=
        (if Params.Control.Flags (Rose.Invocation.Error)
         then Rose.Invocation.Invocation_Error'Pos (Params.Control.Error)
         else 0);

      Rose.System_Calls.Delete_Cap (Pending_Server);
      Pending_Server := Rose.Capabilities.Null_Capability;
   end Call_Pending_Server;

   -----------------
   -- Call_Server --
   -----------------

   overriding procedure Call_Server
     (Item   : in out Probe_Object;
      Server : Rose.Capabilities.Capability;
      Handle : Boolean)
   is
      pragma Unreferenced (Item);
   begin
      if Handle and then not Handling_Interrupt then
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Interrupt_Signal, On_Interrupt'Access);
         Handling_Interrupt := True;
      end if;

      Pending_Server := Server;
   end Call_Server;

   ----------
   -- Name --
   ----------

   overriding function Name (Item : in out Probe_Object) return String is
      pragma Unreferenced (Item);
   begin
      if Terminating then
         Done := True;
         return "terminating";
      end if;

      if not Handling then
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Terminate_Signal, On_Terminate'Access);
         Handling := True;
      end if;

      return "probe";
   end Name;

   ------------------
   -- On_Interrupt --
   ------------------

   procedure On_Interrupt is
      use type Rose.Words.Word_32;
   begin
      Interrupts := Interrupts + 1;
   end On_Interrupt;

   ------------------
   -- On_Terminate --
   ------------------

   procedure On_Terminate is
   begin
      Terminating := True;
   end On_Terminate;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Interfaces.Processes.Interrupt_Probe.Server.Publish
        (Context, Probe'Access);
      loop
         Rose.Server.Receive_Message (Context);

         --  The call is made after Call_Server has replied, so that the
         --  test, which serves it, isn't waiting for the probe.

         if Pending_Server /= Rose.Capabilities.Null_Capability then
            Call_Pending_Server;
         end if;

         exit when Done;
      end loop;
   end Start_Server;

end Probe_Server;
