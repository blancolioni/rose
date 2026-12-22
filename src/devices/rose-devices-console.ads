with Rose.Arch.Layout;
with Rose.Words;                       use Rose.Words;

package Rose.Devices.Console is

   Screen_Start  : constant := Rose.Arch.Layout.Kernel_Virtual_Base
                                + 16#B_8000#;
   --  The text screen, in the boot mapping of physical memory.

   Console_Start : constant := Screen_Start + 2 * 80;

   Num_Lines   : constant := 24;
   Num_Columns : constant := 80;

   type Console_Memory_Array is
     array (0 .. Num_Lines * Num_Columns - 1) of Word_16;
   for Console_Memory_Array'Component_Size use 16;

end Rose.Devices.Console;
