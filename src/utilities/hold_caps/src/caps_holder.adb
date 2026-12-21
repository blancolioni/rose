with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Processes.Restorable.Server;

package body Caps_Holder is

   use type Rose.Capabilities.Capability;
   use type Rose.Invocation.Invocation_Error;

   Held_Count : constant := 2_000;
   --  More than the 1,428 capabilities, 7 of a checkpoint's capability
   --  pages, that restore could read for one process before #1924.

   Held_Endpoint : constant Rose.Objects.Endpoint_Id := 16#4843_1924#;
   --  The endpoint that the capabilities name. Nothing receives on it, so
   --  a send through one of them that doesn't wait fails with
   --  Request_Would_Block, and a send through a capability that is gone
   --  fails otherwise.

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

   Held : array (1 .. Held_Count) of Rose.Capabilities.Capability :=
            (others => Rose.Capabilities.Null_Capability);
   --  The capabilities, each with its index as its identifier. The array
   --  is saved with the rest of the process.

   Restores : Natural := 0;
   --  The restores so far.

   function Bad_Caps return Natural;
   --  The capabilities in Held that don't name Held_Endpoint.

   function Image (X : Natural) return String;
   --  X, with no leading space.

   function Names_Endpoint
     (Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  A send through Cap that doesn't wait fails as a send to an endpoint
   --  of this process does, since this process is not receiving.

   procedure Report (When_Done : String);
   --  Check Held, and write the result to standard output, saying it was
   --  When_Done: "made", or "restore N".

   --------------
   -- Bad_Caps --
   --------------

   function Bad_Caps return Natural is
      Count : Natural := 0;
   begin
      for Cap of Held loop
         if not Names_Endpoint (Cap) then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Bad_Caps;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);

      for Index in Held'Range loop
         Held (Index) :=
           Rose.Server.Create_Endpoint
             (Held_Endpoint, Rose.Objects.Capability_Identifier (Index));
         if Held (Index) = Rose.Capabilities.Null_Capability then
            Ada.Text_IO.Put_Line
              ("hold_caps: FAIL: made " & Image (Index - 1)
               & " capabilities of " & Image (Held_Count));
            return;
         end if;
      end loop;

      Report ("made");
   end Create_Server;

   -----------
   -- Image --
   -----------

   function Image (X : Natural) return String is
      S : constant String := Natural'Image (X);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   --------------------
   -- Names_Endpoint --
   --------------------

   function Names_Endpoint
     (Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Params.Control.Flags (Send) := True;
      Params.Cap := Cap;
      Rose.System_Calls.Invoke_Capability (Params);

      return Params.Control.Flags (Error)
        and then Params.Control.Error = Request_Would_Block;
   end Names_Endpoint;

   ------------
   -- Report --
   ------------

   procedure Report (When_Done : String) is
      Bad : constant Natural := Bad_Caps;
   begin
      if Bad = 0 then
         Ada.Text_IO.Put_Line
           ("hold_caps: " & When_Done & ": " & Image (Held_Count)
            & " capabilities, and each names its endpoint: ok");
      else
         Ada.Text_IO.Put_Line
           ("hold_caps: FAIL: " & When_Done & ": " & Image (Bad) & " of "
            & Image (Held_Count) & " capabilities don't name the endpoint");
      end if;
   end Report;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
   begin
      Restores := Restores + 1;
      Report ("restore " & Image (Restores));
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Caps_Holder;
