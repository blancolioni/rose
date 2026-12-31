with Packages_Server;

procedure Rose.Core.Packages
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Exec            : in out
     Rose.Interfaces.Processes.Exec.Exec_Object'Class;
   Commands        : in out
     Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Archives        : in out
     Rose.Interfaces.Files.Kinded_Writable_Directory
       .Kinded_Writable_Directory_Object'Class;
   Library         : in out
     Rose.Interfaces.Files.Linking_Directory.Linking_Directory_Object'Class;
   System          : out Rose.Capabilities.Capability;
   Library_Admin   : out Rose.Capabilities.Capability;
   User_Layers     : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Packages.Maintenance,
   --  Library_Admin, User_Layers and Replaceable caps, and then the
   --  generated main runs Packages_Server.Start_Server, which never
   --  returns.

   Packages_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Exec            => Exec.Exec_Cap,
      Commands        => Commands.Lookup_Cap,
      Archives        => Archives.Kinded_Writable_Directory_Cap,
      Library         => Library.Linking_Directory_Cap,
      System          => System,
      Library_Admin   => Library_Admin,
      User_Layers     => User_Layers,
      Control         => Control);
end Rose.Core.Packages;
