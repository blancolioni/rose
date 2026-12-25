with Ada.Streams;
with System.Storage_Elements;

with Rose.Interfaces.Entropy.Random.Client;
with Rose.Interfaces.Objects;
with Rose.Random;
with Rose.Random_Source;
with Rose.Words;

package body Rose.Random_Service is

   --  The user-mode IDL target's client (#554). A read raises
   --  Invocation_Error until the driver is seeded, and after a restore
   --  until it is seeded again (ADR 0016, section 3): the readers below
   --  say that it failed, and Rose.Random falls back.

   Source : Rose.Interfaces.Entropy.Random.Client.Random_Client;
   Opened : Boolean := False;

   Largest_Read : constant := 4096;
   --  The most that Entropy.Random gives in a call.

   procedure Read_Bytes
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);
   --  For Rose.Random.

   procedure Read_Word
     (Value   : out Rose.Words.Word_64;
      Success : out Boolean);
   --  For Rose.Random_Source.

   -------------
   -- Is_Open --
   -------------

   function Is_Open return Boolean is
   begin
      return Opened;
   end Is_Open;

   ----------
   -- Open --
   ----------

   procedure Open (Random : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
   begin
      if Opened or else Random = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Entropy.Random.Client.Open (Source, Random);
      Opened := True;
      Rose.Random.Set_Source (Read_Bytes'Access);
      Rose.Random_Source.Set (Read_Word'Access);
   end Open;

   ----------------
   -- Read_Bytes --
   ----------------

   procedure Read_Bytes
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean)
   is
      use Ada.Streams;
      use System.Storage_Elements;
      Next : Storage_Offset := Item'First;
   begin
      Item := (others => 0);
      Success := False;

      while Next <= Item'Last loop
         declare
            Count  : constant Storage_Offset :=
                       Storage_Offset'Min (Item'Last - Next + 1,
                                           Largest_Read);
            Buffer : Stream_Element_Array
                       (1 .. Stream_Element_Offset (Count));
            Last   : Stream_Element_Offset;
         begin
            Source.Read (Buffer, Last);
            if Last /= Buffer'Last then
               Item := (others => 0);
               return;
            end if;
            for I in Buffer'Range loop
               Item (Next + Storage_Offset (I - 1)) :=
                 Storage_Element (Buffer (I));
            end loop;
            Next := Next + Count;
         end;
      end loop;

      Success := True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Item := (others => 0);
         Success := False;
   end Read_Bytes;

   ---------------
   -- Read_Word --
   ---------------

   procedure Read_Word
     (Value   : out Rose.Words.Word_64;
      Success : out Boolean)
   is
      use type Rose.Words.Word_64;
      Bytes : System.Storage_Elements.Storage_Array (1 .. 8);
   begin
      Value := 0;
      Read_Bytes (Bytes, Success);
      if Success then
         for Byte of Bytes loop
            Value := Value * 256 + Rose.Words.Word_64 (Byte);
         end loop;
      end if;
   end Read_Word;

end Rose.Random_Service;
