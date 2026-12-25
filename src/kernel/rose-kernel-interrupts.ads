with Rose.Capabilities;
with Rose.Words;

with Rose.Arch.Interrupts;

package Rose.Kernel.Interrupts is

   type Interrupt_Handler_Status is (Finished, Not_Finished);

   type Interrupt_Handler is access function return Interrupt_Handler_Status;

   type Interrupt_Word_Handler is access
     function (Argument : Rose.Words.Word)
     return Interrupt_Handler_Status;

   type Exception_Handler is access procedure;

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Handler);

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Interrupt_Word_Handler);

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Handler   : Exception_Handler);

   procedure Set_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Object    : Rose.Objects.Object_Id;
      Cap       : Rose.Capabilities.Capability);

   function Has_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector)
      return Boolean;

   function Can_Add_Handler
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector)
      return Boolean;
   --  True if a process may add a handler for Interrupt: it has none, or
   --  it is a level-triggered PIC line whose handlers are all processes.
   --  PCI devices share level-triggered lines, so each of their drivers
   --  has a handler on the line; an edge-triggered line keeps one (#1965).

   function Acknowledge
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Object    : Rose.Objects.Object_Id)
      return Boolean;
   --  The process Object acknowledges an interrupt it was sent on
   --  Interrupt: clear one of its pending handlers there, and return True
   --  if no live handler on the line is still pending, when the line can
   --  be unmasked (#1965).

   function Has_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  True if an interrupt for the process Object, on Endpoint, or on any
   --  endpoint if Endpoint is 0, arrived when the process couldn't take
   --  it, and waits for it to receive (#2016).

   procedure Send_Undelivered
     (Object   : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index);
   --  Send the process Object, which is blocked in a receive on Endpoint,
   --  one of the interrupts that wait for it there. Each handler has its
   --  own, so that every line's interrupt reaches the process; the next
   --  receive gets the next one (#2016).

   procedure Iterate_Cap_Handlers
     (Process : not null access procedure
        (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
         Object    : Rose.Objects.Object_Id;
         Cap       : Rose.Capabilities.Capability));
   --  Call Process for each interrupt that is handled by sending to the
   --  endpoint cap Cap of the process Object.

   procedure Move_Cap_Handlers
     (Object : Rose.Objects.Object_Id;
      Move   : not null access function
        (Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability);
   --  Each interrupt that is handled by sending to an endpoint cap of the
   --  process Object is sent to the cap that Move gives for it instead.
   --  A handover moves the handlers to the new version's caps (#1094).

   function Handle_Interrupt
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Argument  : Rose.Words.Word)
      return Interrupt_Handler_Status;

end Rose.Kernel.Interrupts;
