with System;

with Rose.Addresses;                   use Rose.Addresses;
with Rose.Words;                       use Rose.Words;

package Rose.Arch is

   --  The selectors of the 64-bit GDT (Rose.Arch.GDT). User data comes
   --  before user code, because sysret takes both from one base in the
   --  STAR register: SS is that base plus 8, and CS plus 16 (#186).

   Kernel_CS : constant := 8;
   Kernel_DS : constant := 16;
   User_DS   : constant := 24;
   User_CS   : constant := 32;

   type Privilege_Level is mod 2 ** 2;

   function Port_In_8
     (Port  : Word_16)
      return Word_8;

   function Port_In_16
     (Port  : Word_16)
      return Word_16;

   procedure Port_In_16_Block
     (Port    : Word_16;
      Address : System.Address;
      Count   : Natural);
   --  Read Count words from Port into memory at Address (rep insw)

   function Port_In_32
     (Port  : Word_16)
      return Word_32;

   procedure Port_Out_8
     (Port  : Word_16;
      Value : Word_8);

   procedure Port_Out_16
     (Port  : Word_16;
      Value : Word_16);

   procedure Port_Out_16_Block
     (Port    : Word_16;
      Address : System.Address;
      Count   : Natural);
   --  Write Count words from memory at Address to Port (rep outsw)

   procedure Port_Out_32
     (Port  : Word_16;
      Value : Word_32);

   function Inb
     (Port  : Word_16)
      return Word_8
      renames Port_In_8;

   procedure Outb
     (Port  : Word_16;
      Value : Word_8)
      renames Port_Out_8;

   procedure IO_Wait is null;

   procedure Enable_Interrupts;
   procedure Disable_Interrupts;

   function Has_SSE return Boolean;
   --  True if the processor has SSE and FXSAVE (CPUID). Every x86_64
   --  processor has both; this asks anyway, as on i686.

   procedure Enable_SSE;
   --  Let processes use the FPU and SSE: clear CR0.EM, set CR0.MP and
   --  CR0.NE, set CR4.OSFXSR and CR4.OSXMMEXCPT, and set CR0.TS, so that
   --  a process's first FPU or SSE instruction raises Device_Not_Available
   --  (#170). The kernel itself never uses them (-mgeneral-regs-only).

   procedure Clear_Task_Switched;
   --  Clear CR0.TS, so that FPU and SSE instructions run.

   procedure Save_FPU_State (Area : System.Address);
   --  FXSAVE to Area, which must be 512 bytes, aligned to 16. The 64-bit
   --  form (FXSAVE64) is not used: processes keep 32-bit FPU pointers in
   --  the low 4 GB, so the area has the same layout as on i686.

   procedure Restore_FPU_State (Area : System.Address);
   --  FXRSTOR from Area, which must be 512 bytes, aligned to 16.

   procedure Initialize_FPU_State;
   --  A clean FPU and SSE state: FNINIT, and the default MXCSR, with all
   --  SSE exceptions masked.

   procedure Halt;

   procedure Restart
     with No_Return;
   --  Restart the machine: through the keyboard controller's reset line,
   --  then the reset control register at port 16#CF9#, and if neither
   --  works, a triple fault (#413).

   procedure Copy_Memory
     (From   : Virtual_Address;
      To     : Virtual_Address;
      Length : Virtual_Bytes);

   type Interrupt_Handler is access procedure;
   pragma Convention (C, Interrupt_Handler);

end Rose.Arch;
