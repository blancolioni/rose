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
