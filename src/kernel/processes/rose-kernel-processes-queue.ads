package Rose.Kernel.Processes.Queue is

   procedure Charge_Running;
   --  Charge the cycles since the last charge to the running process, and
   --  to its accounts, as they are now. Choose_Process does this; so does
   --  a change to what the running process serves, so that its cycles
   --  until then are charged to what it served (ADR 0081, section 3;
   --  #2413).

   procedure Choose_Process;

   procedure Queue_Process
     (Process : Rose.Kernel.Processes.Process_Id);

   procedure Dequeue_Process
     (Process : Rose.Kernel.Processes.Process_Id);

   procedure Remove_Process
     (Process : Rose.Kernel.Processes.Process_Id);
   --  Take Process off its queue, if it is on it.

   procedure Resume_Current_Process;

   procedure Quantum_Finished (Process : Rose.Kernel.Processes.Process_Id);

end Rose.Kernel.Processes.Queue;
