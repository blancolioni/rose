with Rose.Capabilities;

package Rights_Server is

   --  The rights broker (ADR 0021): it holds the caps that grant
   --  authority, and gives one out only if its policy allows the user who
   --  asks. The policy and the grants are in the process's memory, so
   --  they persist with it.

   procedure Create_Server
     (Clock_Admin : Rose.Capabilities.Capability;
      Observer    : Rose.Capabilities.Capability;
      Local_Ports : Rose.Capabilities.Capability;
      Packages    : Rose.Capabilities.Capability;
      Zones       : Rose.Capabilities.Capability);
   --  Serve Rights and Rights_Admin. Clock_Admin is the cap of the clock's
   --  admin interface, which the role Clock_Admin_Service grants, and
   --  Observer an observer of the root bank, which the role
   --  System_Observer_Service grants, or the null cap if there is none.
   --  Local_Ports is net's, which the role Local_Ports_Service grants,
   --  and Packages the system's Packages.Maintenance, which the role
   --  System_Packages_Service grants (ADR 0077, section 2), and Zones
   --  zones's Zones_Admin, which the role Zones_Admin_Service grants (ADR
   --  0079, section 8); each of the last three is the null cap if its
   --  server isn't running.

   function Rights_Cap return Rose.Capabilities.Capability;
   function Admin_Cap return Rose.Capabilities.Capability;

   procedure Start_Server;

end Rights_Server;
