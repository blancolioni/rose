with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Packages_Server is

   --  The server of Rose.Core.Packages: the packages installed for
   --  everyone, served as Packages.Maintenance (ADR 0077, section 2). A
   --  lookup finds a command in the base system's registry first, then
   --  in the system's packages, so that no package hides a base command.
   --  Until installing is done (#2193), the table is empty. A new version
   --  of the program can take over from a running one (ADR 0032), with
   --  the table.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The table, for a new version or a save.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The table of the version that this one takes over from, which the
   --  main reads before it calls the command.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Exec            : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Archives        : Rose.Capabilities.Capability;
      System          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Keep Exec, exec's Processes.Exec, Commands, the registry's
   --  Commands.Lookup, and Archives, the Writable_Directory of
   --  system/packages, and attach the system's Packages.Maintenance, with
   --  the identifier that the state had, if this version took over.
   --  Return its cap, System, and the Replaceable cap, Control.
   --  Cap_Set_Service is the cap set server's Constructor, for the
   --  handover.

   procedure Start_Server;
   --  Serve, and never return.

end Packages_Server;
