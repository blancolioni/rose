with Rose.Kernel.Modules;

package Rose.Kernel.Processes.Init is

   procedure Init_Process_Table;

   function Load_Boot_Module
     (Priority    : Process_Priority;
      Module      : Rose.Kernel.Modules.Module_Index;
      Oid         : Rose.Objects.Boot_Process_Object_Id;
      Would_Wait  : out Boolean)
      return Rose.Kernel.Processes.Process_Id;
   --  Load boot module Module as a new process with object id Oid, which
   --  no live process may have. If the kernel's heap is too low, and mem
   --  has been asked for more, it returns the null process id with
   --  Would_Wait True: the launcher waits for mem's answer, and asks
   --  again (Heap_For_Boot_Module, #2304).

end Rose.Kernel.Processes.Init;
