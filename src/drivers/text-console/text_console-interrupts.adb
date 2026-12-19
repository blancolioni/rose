with Rose.Invocation;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

package body Text_Console.Interrupts is

   use type Rose.Capabilities.Capability;

   Interrupt_Cap : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Is_Held       : Boolean := False;
   Reader        : Rose.Objects.Capability_Identifier := 0;

   -------------
   -- Current --
   -------------

   function Current return Rose.Capabilities.Capability is (Interrupt_Cap);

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

   function Send return Boolean is
      use type Rose.Words.Word;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Interrupt_Cap = Rose.Capabilities.Null_Capability
        or else Is_Held
      then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Interrupt_Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      --  The reply's word is 1 if the process ignores Interrupt (#1579):
      --  nothing was cut short, and its reads still wait for keys.

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Data (0) = 1
      then
         return False;
      end if;

      Rose.Server.Close_Deferred_Calls (Reader);
      return True;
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

   ----------------
   -- Set_Reader --
   ----------------

   procedure Set_Reader
     (Identifier : Rose.Objects.Capability_Identifier)
   is
   begin
      Reader := Identifier;
   end Set_Reader;

end Text_Console.Interrupts;
