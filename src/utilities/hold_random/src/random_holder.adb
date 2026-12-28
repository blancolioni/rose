with Ada.Streams;
with Ada.Text_IO;

with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Entropy.Random.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;

package body Random_Holder is

   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;

   Seeded_Bit : constant := 8;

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

   Random     : Rose.Interfaces.Entropy.Random.Client.Random_Client;
   Signal_Cap : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   --  The driver, and the signal cap that it invokes once it is seeded.

   subtype Held_Bytes is Ada.Streams.Stream_Element_Array (1 .. 32);

   Held : Held_Bytes := (others => 0);
   Has_Held : Boolean := False;
   --  The bytes read once the driver was first seeded, which the
   --  checkpoint saves.

   Waiting : Boolean := False;
   Refused : Boolean := False;
   --  Waiting is True from a restore until the driver is seeded again.
   --  Refused is True if the read at the restore was refused.

   procedure On_Seeded;
   --  The driver is seeded: keep its bytes the first time, and after a
   --  restore, compare them with those kept.

   function Read (Item : out Held_Bytes) return Boolean;
   --  Read Item from the driver. False if the read was refused or short.

   procedure Wait_For_Seed;
   --  Ask the driver to invoke the signal cap once it is seeded.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Random        : Rose.Capabilities.Capability)
   is
   begin
      if Random = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put_Line ("hold_random: FAIL: no random driver");
         return;
      end if;

      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Seeded_Bit, On_Seeded'Access);

      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Signal_Cap := Rose.System_Calls.Create_Signal_Cap (Seeded_Bit);
      if Signal_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put_Line ("hold_random: FAIL: no signal cap");
         return;
      end if;

      Rose.Interfaces.Entropy.Random.Client.Open
        (Random_Holder.Random, Random);
      Wait_For_Seed;
   end Create_Server;

   ---------------
   -- On_Seeded --
   ---------------

   procedure On_Seeded is
      Fresh : Held_Bytes;
   begin
      if not Has_Held then
         if Read (Held) then
            Has_Held := True;
            Ada.Text_IO.Put_Line ("hold_random: holding 32 bytes");
         else
            Ada.Text_IO.Put_Line
              ("hold_random: FAIL: refused once seeded");
         end if;
         return;
      end if;

      if not Waiting then
         return;
      end if;
      Waiting := False;

      if not Read (Fresh) then
         Ada.Text_IO.Put_Line
           ("hold_random: restored: FAIL: refused once seeded");
      elsif Fresh = Held then
         Ada.Text_IO.Put_Line
           ("hold_random: restored: FAIL: the bytes are those from"
            & " before the checkpoint");
      elsif Refused then
         Ada.Text_IO.Put_Line
           ("hold_random: restored: refused until seeded, and the bytes"
            & " differ from before the checkpoint");
      else
         Ada.Text_IO.Put_Line
           ("hold_random: restored: seeded already, and the bytes"
            & " differ from before the checkpoint");
      end if;
   end On_Seeded;

   ----------
   -- Read --
   ----------

   function Read (Item : out Held_Bytes) return Boolean is
      Last : Ada.Streams.Stream_Element_Offset;
   begin
      Item := (others => 0);
      Random.Read (Item, Last);
      return Last = Item'Last;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Read;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
      Probe      : Held_Bytes;
      Was_Seeded : Boolean;
   begin
      if not Has_Held then
         Ada.Text_IO.Put_Line
           ("hold_random: restored: FAIL: nothing was held");
         return;
      end if;

      --  The driver is unseeded by the restore, and rekeyed with fresh
      --  input (ADR 0016, section 3). A read refused now has to be
      --  because it isn't seeded. Ask whether it is seeded before the
      --  read, not after: it can be seeded between the two, and then a
      --  read refused while it was unseeded looked like one refused
      --  while seeded (nightly of 2026-12-28). Only a restore unseeds it,
      --  so seeded before the read means seeded during it.

      Was_Seeded := Random.Is_Seeded;
      Refused := not Read (Probe);
      if Refused and then Was_Seeded then
         Ada.Text_IO.Put_Line
           ("hold_random: restored: FAIL: refused while seeded");
         return;
      end if;

      Waiting := True;
      Wait_For_Seed;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put_Line
           ("hold_random: restored: FAIL: the driver can't be reached");
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -------------------
   -- Wait_For_Seed --
   -------------------

   procedure Wait_For_Seed is
   begin
      Random.Notify_Seeded (Signal_Cap);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put_Line
           ("hold_random: FAIL: the driver can't be reached");
   end Wait_For_Seed;

end Random_Holder;
