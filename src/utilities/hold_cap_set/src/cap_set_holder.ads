with Rose.Capabilities;

package Cap_Set_Holder is

   --  Hold a cap set across a restore, and check it each time the
   --  process is restored (#825, #1310).

   procedure Create_Server
     (Commands        : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability);
   --  Make a cap set through Cap_Set_Service, the cap set server's
   --  Bank_Constructor interface, and put Commands, the command
   --  registry's Lookup interface, and Cap_Set_Service in it. Serve
   --  Restorable, so that the kernel says when the process is restored.

   procedure Start_Server;
   --  Serve. It does not return.

end Cap_Set_Holder;
