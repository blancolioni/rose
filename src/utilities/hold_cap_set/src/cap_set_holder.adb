with Ada.Text_IO;

with Rose.Invocation;
with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Caps.Bank_Constructor.Client;
with Rose.Interfaces.Caps.Releasable_Cap_Set.Client;
with Rose.Interfaces.Processes.Restorable.Server;

package body Cap_Set_Holder is

   use type Rose.Capabilities.Capability;

   Context : Rose.Server.Server_Context;

   type Holder_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Holder_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Holder_Object);

   The_Holder : aliased Holder_Object;

   Set_Cap : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  The set's Releasable_Cap_Set interface. The set is in the cap set
   --  server's memory, and this cap in this process's table, so a
   --  checkpoint saves both.

   Set_Length : constant := 2;

   function Check return String;
   --  Check the set: "" if it has its two capabilities and both work,
   --  and otherwise what is wrong.

   function Works (Cap : Rose.Capabilities.Capability) return Boolean;
   --  A call through Cap, which names an interface, is answered with its
   --  endpoints.

   -----------
   -- Check --
   -----------

   function Check return String is
      use Rose.Interfaces.Caps.Releasable_Cap_Set.Client;
   begin
      if Set_Cap = Rose.Capabilities.Null_Capability then
         return "there is no set";
      end if;

      declare
         Set    : Releasable_Cap_Set_Client := From_Cap (Set_Cap);
         Length : constant Natural := Set.Length;
      begin
         if Length /= Set_Length then
            return "the set has" & Natural'Image (Length)
              & " capabilities";
         end if;

         for Index in 1 .. Set_Length loop
            declare
               Cap : constant Rose.Capabilities.Capability :=
                       Set.Get_Cap (Index);
               Ok  : constant Boolean := Works (Cap);
            begin
               if Cap /= Rose.Capabilities.Null_Capability then
                  Rose.System_Calls.Delete_Cap (Cap);
               end if;
               if not Ok then
                  return "capability" & Positive'Image (Index)
                    & " of the set doesn't work";
               end if;
            end;
         end loop;
      end;

      return "";
   exception
      when others =>
         return "the set raised an exception";
   end Check;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Commands        : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);

      begin
         declare
            use Rose.Interfaces.Caps.Releasable_Cap_Set.Client;
            Constructor : Rose.Interfaces.Caps.Bank_Constructor.Client
              .Bank_Constructor_Client :=
                Rose.Interfaces.Caps.Bank_Constructor.Client.From_Cap
                  (Cap_Set_Service);
         begin
            Set_Cap := Constructor.Create;
            declare
               Set : Releasable_Cap_Set_Client := From_Cap (Set_Cap);
            begin
               Set.Append (Commands);
               Set.Append (Cap_Set_Service);
            end;
         end;
      exception
         when others =>
            Ada.Text_IO.Put_Line
              ("hold_cap_set: FAIL: the set could not be made");
            return;
      end;

      declare
         Problem : constant String := Check;
      begin
         if Problem = "" then
            Ada.Text_IO.Put_Line
              ("hold_cap_set: holding a set of two capabilities");
         else
            Ada.Text_IO.Put_Line ("hold_cap_set: FAIL: " & Problem);
         end if;
      end;
   end Create_Server;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
      Problem : constant String := Check;
   begin
      if Problem = "" then
         Ada.Text_IO.Put_Line
           ("hold_cap_set: restored: the set has its two capabilities, "
            & "and they work");
      else
         Ada.Text_IO.Put_Line
           ("hold_cap_set: FAIL: restored: " & Problem);
      end if;
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Works --
   -----------

   function Works (Cap : Rose.Capabilities.Capability) return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Receive_Caps (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         return False;
      end if;

      --  The interface's endpoints, which aren't needed.

      if Params.Control.Flags (Rose.Invocation.Send_Caps) then
         for I in 0 .. Params.Control.Last_Recv_Cap loop
            Rose.System_Calls.Delete_Cap (Params.Caps (I));
         end loop;
      end if;

      return True;
   end Works;

end Cap_Set_Holder;
