with Rose.Limits;

package Rose.Kernel.Limits is

   Max_Processes : constant := Rose.Limits.Max_Processes;
   Max_Open_Calls : constant := Rose.Limits.Max_Open_Calls;

   Boot_Processes : constant := Rose.Limits.Mem_Boot_Entries;
   --  The processes the kernel's boot reservation has room for: the boot
   --  modules, and what they launch before the memory server adds to the
   --  kernel heap.

end Rose.Kernel.Limits;
