with Ada.Streams;
with Interfaces;

with Rose.Interfaces.Entropy.Source.Client;
with Rose.Interfaces.Objects;
with Rose.Random;
with Rose.Words;

package body Rose.Entropy_Feeds is

   use Ada.Streams;
   use Standard.Interfaces;

   Source : Rose.Interfaces.Entropy.Source.Client.Source_Client;
   Opened : Boolean := False;

   Timings : Stream_Element_Array (1 .. 4 * Batch) := (others => 0);
   Count   : Natural := 0;
   Latest  : Unsigned_64 := 0;
   --  Count timings, each four bytes with the lowest first, and the
   --  whole counter at the latest of them.

   ----------
   -- Note --
   ----------

   procedure Note is
      Now : constant Unsigned_64 := Rose.Random.Timestamp;
      Low : Unsigned_32 := Unsigned_32 (Now and 16#FFFF_FFFF#);
   begin
      if not Opened then
         return;
      end if;

      --  The counter went backwards: the batch so far is from before a
      --  restore, and is dropped.

      if Now < Latest then
         Count := 0;
      end if;
      Latest := Now;

      for I in 1 .. 4 loop
         Timings (Stream_Element_Offset (4 * Count + I)) :=
           Stream_Element (Low and 16#FF#);
         Low := Shift_Right (Low, 8);
      end loop;
      Count := Count + 1;

      if Count = Batch then
         Count := 0;
         begin
            Source.Add_Credited
              (Data => Timings,
               Bits => Rose.Words.Word (Batch));
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end if;
   end Note;

   ----------
   -- Open --
   ----------

   procedure Open (Source_Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
   begin
      Opened := False;
      Count := 0;
      if Source_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Entropy.Source.Client.Open (Source, Source_Cap);
         Opened := True;
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Opened := False;
   end Open;

end Rose.Entropy_Feeds;
