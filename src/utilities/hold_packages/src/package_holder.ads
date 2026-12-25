with Rose.Capabilities;

package Package_Holder is

   --  Hold the system's layer of packages across a restore, and check the
   --  test package that init installed the first time the process is
   --  restored, and then remove it (#2193).

   procedure Create_Server
     (Layer    : Rose.Capabilities.Capability;
      Archives : Rose.Capabilities.Capability;
      Library  : Rose.Capabilities.Capability);
   --  Hold Layer, the system's Packages.Maintenance, Archives, the
   --  Writable_Directory of the packages server's archives, and Library,
   --  the library's Directory, and serve Restorable, so that the kernel
   --  says when the process is restored.

   procedure Start_Server;
   --  Serve. It does not return.

end Package_Holder;
