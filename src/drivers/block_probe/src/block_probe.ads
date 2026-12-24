with Rose.Capabilities;

package Block_Probe is

   --  block_probe is the boot tests' user of usb-storage's block arrays
   --  (#1780). It registers with usb-storage's Storage.Block_Devices, and
   --  for each stick that usb-storage tells it has come, it reads the
   --  pattern that the test script wrote into the test stick's image,
   --  writes another pattern, flushes it and reads it back, and says on
   --  the console what it found. When usb-storage says that a stick has
   --  gone, it checks that a call through the old block array fails. A
   --  stick without the first pattern isn't the test stick, and it lets
   --  it go untouched, apart from that read (#2035). Only a test install
   --  has it.

   pragma Pure (Block_Probe);

   --  The caps of block_probe.driver, after its Process (1), and then the
   --  console and usb-storage's Block_Devices, which the installer gives
   --  it (requires_block_devices).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 3;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 4;
   Block_Devices_Cap   : constant Rose.Capabilities.Capability := 5;

   --  The test stick's patterns (scripts/usb-stick-pattern): the first,
   --  which the script writes into the image before the boot, is 64 KiB
   --  from byte 65536, block 128, whose byte K is (K * 31 + 7) mod 251.
   --  block_probe writes the second, 64 KiB from byte 262144, block 512,
   --  whose byte K is (K * 13 + 101) mod 253, and the script finds it in
   --  the image once QEMU has stopped.

   Pattern_Bytes : constant := 65536;
   Read_Block    : constant := 128;
   Write_Block   : constant := 512;

end Block_Probe;
