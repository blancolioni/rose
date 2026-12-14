with Rose.Invocation;
with Rose.System_Calls;

package body Text_Console.Interrupts is

   use type Rose.Capabilities.Capability;

   Interrupt_Cap : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Is_Held       : Boolean := False;

   ----------
   -- Drop --
   ----------

   procedure Drop (Signal : Rose.Capabilities.Capability) is
   begin
      if Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Signal);
      end if;
   end Drop;

   ----------
   -- Hold --
   ----------

   procedure Hold (Held : Boolean) is
   begin
      Is_Held := Held;
   end Hold;

   ----------
   -- Send --
   ----------

   procedure Send is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Interrupt_Cap /= Rose.Capabilities.Null_Capability
        and then not Is_Held
      then
         Rose.System_Calls.Initialize_Send (Params, Interrupt_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Send;

   ---------
   -- Set --
   ---------

   procedure Set (Signal : Rose.Capabilities.Capability) is
   begin
      if Signal /= Interrupt_Cap then
         Drop (Interrupt_Cap);
      end if;
      Interrupt_Cap := Signal;
   end Set;

end Text_Console.Interrupts;
