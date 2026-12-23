with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Open_Hold.Server;

package body Open_Hold_Server is

   Context : Rose.Server.Server_Context;

   type Hold_Object is
     limited new Rose.Interfaces.Open_Hold.Server.Open_Hold_Interface
   with null record;

   overriding function Open_Hold_Cap
     (Item : in out Hold_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Open_Hold.Server.Cap_Of (Context, Item));

   overriding function Wait (Item : in out Hold_Object) return Natural;

   overriding procedure Answer
     (Item  : in out Hold_Object;
      Value : Natural);

   The_Hold : aliased Hold_Object;

   Answering    : Boolean := False;
   Answer_Value : Natural := 0;
   --  Answer is unblocking the deferred calls of Wait, with Answer_Value.

   ------------
   -- Answer --
   ------------

   overriding procedure Answer
     (Item  : in out Hold_Object;
      Value : Natural)
   is
      pragma Unreferenced (Item);
      Identifier : constant Rose.Objects.Capability_Identifier :=
        Rose.Interfaces.Open_Hold.Server.Identifier_Of
          (Context, The_Hold'Access);
   begin
      Answering := True;
      Answer_Value := Value;
      Rose.Server.Unblock
        (Context, Rose.Interfaces.Open_Hold.Wait_Endpoint, Identifier);
      Answering := False;
   end Answer;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server (Held : out Rose.Capabilities.Capability) is
      Error : Rose.Invocation.Invocation_Error;
      pragma Warnings (Off, Error);
      --  Not read: hold_open_calls finds out whether it worked.
   begin
      Rose.Interfaces.Open_Hold.Server.Attach (Context, The_Hold'Access);
      Held := Rose.Interfaces.Open_Hold.Server.Cap_Of (Context, The_Hold);

      --  Open_Hold's members, so that hold_open_calls can bind them,
      --  before and after a restore (ADR 0075, #2021). Until the
      --  generated server declares them itself (#2022), it is done here.
      --  If it fails, hold_open_calls says so when it binds.

      Rose.System_Calls.Declare_Members
        (Rose.Interfaces.Open_Hold.Open_Hold_Interface,
         Rose.System_Calls.Endpoint_Id_Array'
           (Rose.Interfaces.Open_Hold.Wait_Endpoint,
            Rose.Interfaces.Open_Hold.Answer_Endpoint),
         Error);
   end Create_Server;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------
   -- Wait --
   ----------

   overriding function Wait (Item : in out Hold_Object) return Natural is
      pragma Unreferenced (Item);
   begin
      if Answering then
         return Answer_Value;
      end if;

      Rose.Server.Block_Current_Request (Context);
      return 0;
   end Wait;

end Open_Hold_Server;
