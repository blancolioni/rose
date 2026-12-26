--  The parts of init's boot sequence (Init.Boot, generated from
--  boot.yaml) that aren't wiring, and what Init.Boot uses to copy caps
--  from the servers it launches (#374).

with Rose.Capabilities;
with Rose.Objects;

package Init.Boot_Steps is

   function Copy
     (Copy_Cap   : Rose.Capabilities.Capability;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier := 0)
      return Rose.Capabilities.Capability;
   --  A cap for Endpoint, copied from the process whose copy cap is
   --  Copy_Cap.  The process may not have made the endpoint yet, so this
   --  tries again a few times.  If it still fails, init reports it and
   --  exits.

   procedure Wait (Milliseconds : Natural);
   --  Wait for the timer, which must have been launched.

   procedure Set_Console;
   --  Make the boot console where Init.Calls.Send_String reports.

   procedure End_Boot_Cap_Sets;
   --  Boot is done: init launches no more boot modules, so release
   --  bootcaps, which ends, and with it every boot module's cap set
   --  (#826). Init's own caps to it are deleted.

   procedure Find_Install_Image;
   --  On the install media, ask the kernel for the install image, which
   --  GRUB loads for an install from a USB stick (#1773), and set
   --  Init.Boot.Install_Image_Range_Cap to the cap that maps it. It stays
   --  null if there is no image.

   procedure Choose_Install_Media;
   --  Set Init.Boot.Install_Media_Cap, which isofs reads the install
   --  media from: the ramdisk if there is an install image, and ata's
   --  hd1, the CD, if not.

   procedure Load_Partitions;

   procedure Connect_Page_Log;
   --  Give mem the log server's Page_Log (ADR 0028). Mem is launched
   --  before the log server.

   procedure Connect_Process_Banks;
   --  Give mem the storage server's Process_Banks (ADR 0015, #750), which
   --  records each process's own bank. Mem is launched before the store.
   --  Launch partition servers for the swap and log partitions that scan
   --  found on hd0.  The install media's init also launches them for the
   --  BIOS boot partition, the boot partition, and block 0, which
   --  restore-install writes the boot loader to (#322).

end Init.Boot_Steps;
