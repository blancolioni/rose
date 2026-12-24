with Rose.Capabilities;

package Media.Server is

   procedure Create_Server
     (Clock : Rose.Capabilities.Capability;
      Root  : out Rose.Capabilities.Capability);
   --  Open the console and Clock, register with usb-storage's
   --  Block_Devices, and attach the root directory, whose Directory
   --  interface is Root. The sticks that usb-storage tells of are read
   --  once the server is started.

   procedure Start_Server;
   --  Serve, and never return.

end Media.Server;
