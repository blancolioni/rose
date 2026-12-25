with Packages_Server;

procedure Rose.Core.Packages
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Exec            : in out
     Rose.Interfaces.Processes.Exec.Exec_Object'Class;
   Commands        : in out
     Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Archives        : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   System          : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Packages.Maintenance and
   --  Replaceable caps, and then the generated main runs
   --  Packages_Server.Start_Server, which never returns.

   Packages_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Exec            => Exec.Exec_Cap,
      Commands        => Commands.Lookup_Cap,
      Archives        => Archives.Writable_Directory_Cap,
      System          => System,
      Control         => Control);
end Rose.Core.Packages;
