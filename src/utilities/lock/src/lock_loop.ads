with Rose.Capabilities;

package Lock_Loop is

   --  The lock process (ADR 0018, sections 2 and 5, #507): at each restore
   --  it asks for the password of the user whose session is at the
   --  console, and unlocks the console when it is given.

   procedure Create_Server
     (Lock     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Auth     : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability);
   --  Keep the console's Console_Lock, the command registry, the timer
   --  and auth, which login is given, and the system directory, from
   --  whose library login's library roles are bound (ADR 0062). Serve
   --  Restorable and Session_Lock, whose interface cap is Control.

   procedure Start_Server
     with No_Return;
   --  Serve the supervisor, and run the lock prompt after each restore.
   --  It does not return.

end Lock_Loop;
