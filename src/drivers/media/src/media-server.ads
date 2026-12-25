with Rose.Capabilities;

package Media.Server is

   procedure Create_Server
     (Clock     : Rose.Capabilities.Capability;
      Zones_Cap : Rose.Capabilities.Capability;
      Root      : out Rose.Capabilities.Capability);
   --  Open the console, Clock and Zones_Cap, zones's Time.Zones, register
   --  with usb-storage's Block_Devices, and attach the root directory,
   --  whose Directory interface is Root. The sticks that usb-storage
   --  tells of are read once the server is started, each in the system's
   --  zone, which Zones_Cap gives, or as UTC if it is null (ADR 0079,
   --  section 7).

   procedure Start_Server;
   --  Serve, and never return.

end Media.Server;
