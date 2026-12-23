with USB_UHCI_Server;

procedure Rose.Core.USB_UHCI
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Replaceable cap, and then the
   --  generated main runs USB_UHCI_Server.Start_Server, which never
   --  returns.

   USB_UHCI_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Control         => Control);
end Rose.Core.USB_UHCI;
