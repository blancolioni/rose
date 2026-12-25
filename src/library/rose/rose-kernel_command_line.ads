with Rose.Capabilities;

package Rose.Kernel_Command_Line is

   --  The words of the kernel's command line, which a program reads
   --  through a cap to the boot loader's tag 1 (boot-tag 1 in its .driver
   --  file).

   function Has_Argument
     (Command_Line : Rose.Capabilities.Capability;
      Name         : String)
      return Boolean;
   --  True if Name is one of the command line's words. False if it isn't,
   --  or if Command_Line can't be read.

end Rose.Kernel_Command_Line;
