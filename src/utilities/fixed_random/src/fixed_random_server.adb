with Ada.Streams;
with Interfaces;
with System.Storage_Elements;

with Rose.Crypto.ChaCha20;
with Rose.Invocation;
with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Entropy.Random.Server;

package body Fixed_Random_Server is

   use Ada.Streams;
   use System.Storage_Elements;

   package ChaCha20 renames Rose.Crypto.ChaCha20;
   package Random_Server renames Rose.Interfaces.Entropy.Random.Server;

   use type Interfaces.Unsigned_64;

   Context : aliased Rose.Server.Server_Context;

   Position : Interfaces.Unsigned_64 := 0;
   --  The number of bytes of the keystream that have been read.

   type Random_Object is
     new Random_Server.Random_Interface with null record;

   overriding function Reader_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability;

   overriding function Random_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Read
     (Item   : in out Random_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  The next Buffer'Length bytes of the keystream.

   overriding function Is_Seeded
     (Item : in out Random_Object)
      return Boolean;
   --  True: the generator is always seeded.

   overriding procedure Notify_Seeded
     (Item : in out Random_Object;
      Cap  : Rose.Capabilities.Capability);
   --  Signal Cap at once: the generator is always seeded.

   The_Random : aliased Random_Object;

   -------------------
   -- Create_Server --
   -------------------

   function Create_Server return Rose.Capabilities.Capability is
   begin
      Random_Server.Attach (Context, The_Random'Access);
      return Random_Server.Cap_Of (Context, The_Random);
   end Create_Server;

   ---------------
   -- Is_Seeded --
   ---------------

   overriding function Is_Seeded
     (Item : in out Random_Object)
      return Boolean
   is
      pragma Unreferenced (Item);
   begin
      return True;
   end Is_Seeded;

   -------------------
   -- Notify_Seeded --
   -------------------

   overriding procedure Notify_Seeded
     (Item : in out Random_Object;
      Cap  : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.System_Calls.Delete_Cap (Cap);
   end Notify_Seeded;

   ----------------
   -- Random_Cap --
   ----------------

   overriding function Random_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability
   is (Random_Server.Cap_Of (Context, Item));

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Random_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
      Zero_Key   : constant ChaCha20.Key := (others => 0);
      Zero_Nonce : constant ChaCha20.Nonce := (others => 0);
      Block      : ChaCha20.Block := (others => 0);
   begin
      for I in Buffer'Range loop
         declare
            Offset : constant Storage_Offset :=
              Storage_Offset (Position mod ChaCha20.Block_Length) + 1;
         begin
            if Offset = 1 or else I = Buffer'First then
               ChaCha20.Block_Function
                 (Zero_Key,
                  ChaCha20.Block_Counter
                    (Position / ChaCha20.Block_Length),
                  Zero_Nonce, Block);
            end if;
            Buffer (I) := Stream_Element (Block (Offset));
            Position := Position + 1;
         end;
      end loop;
      Last := Buffer'Last;
   end Read;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability
   is (Random_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Entropy.Random.Reader_Interface));

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Fixed_Random_Server;
