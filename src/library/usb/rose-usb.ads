with Rose.Words;

package Rose.USB is

   --  USB as every controller process sees it (ADR 0070, section 1,
   --  #1778): the standard requests and descriptors, and setting up a
   --  device that is plugged in to a root port. They are written against
   --  Rose.USB.Controllers, so usb-uhci, and later usb-ohci and usb-ehci,
   --  link the same code, and each provides only its own controller.

   pragma Pure (Rose.USB);

   type Byte_Array is array (Positive range <>) of Rose.Words.Word_8;

   type Device_Address is range 0 .. 127;
   --  A device's address on its bus

   Default_Address : constant Device_Address := 0;
   --  Where a device answers after a reset, until SET_ADDRESS gives it
   --  its own

   type Speed_Type is (Low_Speed, Full_Speed, High_Speed);

   function Speed_Name (Speed : Speed_Type) return String
   is (case Speed is
          when Low_Speed  => "low speed",
          when Full_Speed => "full speed",
          when High_Speed => "high speed");

   type Transfer_Status is (Completed, Stalled, Timed_Out, Failed);
   --  How a transfer ended. Stalled: the device refused the request.
   --  Timed_Out: the device didn't answer in time. Failed: anything
   --  else, such as a transfer too long for the controller.

end Rose.USB;
