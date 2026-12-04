with Auth_Server;

procedure Rose.Core.Auth
  (Find_Command    : in out Rose.Interfaces.Commands.Lookup
    .Lookup_Object'Class;
   Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Kinds           : in out Rose.Interfaces.Files.Kind_Table
     .Kind_Table_Object'Class;
   Auth            : out Rose.Capabilities.Capability;
   Admin           : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   Auth_Server.Create_Server
     (Commands        => Find_Command.Lookup_Cap,
      Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Clock           => Clock_Service.Clock_Cap,
      Kinds           => Kinds.Kind_Table_Cap,
      Control         => Control);
   Auth := Auth_Server.Auth_Cap;
   Admin := Auth_Server.Admin_Cap;
end Rose.Core.Auth;
