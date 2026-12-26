with Ada.Numerics.Discrete_Random;
with Ada.Streams;
with Ada.Text_IO;
with Interfaces;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Interfaces.Objects;
with Rose.Random;

procedure Rose.Core.Random_Test
  (Random_Service : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Sink_Service   : in out
     Rose.Interfaces.Entropy.Sink.Sink_Object'Class;
   Show           : Boolean := False)
is
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;

   subtype Page is Ada.Streams.Stream_Element_Array (1 .. 4096);

   First, Second : Page;
   Last          : Ada.Streams.Stream_Element_Offset;
   Seeded        : Boolean;

   procedure Check_Library;
   --  Rose.Random and Ada.Numerics' seeds read the role, which the
   --  generated main opened (#1876).

   procedure Show_First_Bytes;
   --  Read 16 bytes, and write them in hex (#2228).

   -------------------
   -- Check_Library --
   -------------------

   procedure Check_Library is
      use type System.Storage_Elements.Storage_Array;

      package Word_Generators is
        new Ada.Numerics.Discrete_Random (Standard.Interfaces.Unsigned_32);

      type Draws is array (1 .. 4) of Standard.Interfaces.Unsigned_32;

      function Draw (Gen : Word_Generators.Generator) return Draws
      is ((Word_Generators.Random (Gen), Word_Generators.Random (Gen),
           Word_Generators.Random (Gen), Word_Generators.Random (Gen)));

      A, B       : Word_Generators.Generator;
      One, Two   : System.Storage_Elements.Storage_Array (1 .. 16);
      Filled     : Boolean;
      In_Range   : Boolean := True;
   begin
      if not Rose.Random.Has_Service then
         Ada.Text_IO.Put_Line ("random: Rose.Random has no service");
         return;
      end if;

      Rose.Random.Fill_Secret (One, Filled);
      if Filled then
         Rose.Random.Fill_Secret (Two, Filled);
      end if;
      if Filled and then One /= Two then
         Ada.Text_IO.Put_Line ("random: Rose.Random reads the cap");
      else
         Ada.Text_IO.Put_Line ("random: Rose.Random's reads failed");
      end if;

      for I in 1 .. 100 loop
         In_Range := In_Range and then Rose.Random.Uniform (3, 5) in 3 .. 5;
      end loop;
      if not In_Range then
         Ada.Text_IO.Put_Line ("random: Uniform out of range");
      end if;

      --  Without the role, each Reset seeds from the clock, which this
      --  command has no role for, and otherwise from GNAT's default seed,
      --  so the two would be the same.

      Word_Generators.Reset (A);
      Word_Generators.Reset (B);
      if Draw (A) /= Draw (B) then
         Ada.Text_IO.Put_Line ("random: Ada.Numerics resets differ");
      else
         Ada.Text_IO.Put_Line ("random: Ada.Numerics resets equal");
      end if;
   end Check_Library;

   ----------------------
   -- Show_First_Bytes --
   ----------------------

   procedure Show_First_Bytes is
      Digits_Of : constant String := "0123456789abcdef";
      Bytes     : Ada.Streams.Stream_Element_Array (1 .. 16);
      Text      : String (1 .. 32);
   begin
      Random_Service.Read (Bytes, Last);
      if Last /= Bytes'Last then
         Ada.Text_IO.Put_Line ("random: short read");
         return;
      end if;

      for I in Bytes'Range loop
         Text (Natural (I) * 2 - 1) :=
           Digits_Of (Natural (Bytes (I)) / 16 + 1);
         Text (Natural (I) * 2) :=
           Digits_Of (Natural (Bytes (I)) mod 16 + 1);
      end loop;
      Ada.Text_IO.Put_Line ("random: first bytes " & Text);
   end Show_First_Bytes;

begin
   if Sink_Service.Sink_Cap = Rose.Capabilities.Null_Capability then
      Ada.Text_IO.Put_Line ("sink: none");
   else
      begin
         Sink_Service.Add ((1, 2, 3, 4, 5, 6, 7, 8));
         Ada.Text_IO.Put_Line ("sink: added");
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Ada.Text_IO.Put_Line ("sink: unreachable");
      end;
   end if;

   if Random_Service.Random_Cap = Rose.Capabilities.Null_Capability then
      Ada.Text_IO.Put_Line ("random: none");
      return;
   end if;

   Seeded := Random_Service.Is_Seeded;

   if not Seeded then
      Ada.Text_IO.Put_Line ("random: not seeded");
      begin
         Random_Service.Read (First (1 .. 16), Last);
         Ada.Text_IO.Put_Line ("random: read while not seeded");
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Ada.Text_IO.Put_Line ("random: read refused");
      end;
      return;
   end if;

   Ada.Text_IO.Put_Line ("random: seeded");

   if Show then
      Show_First_Bytes;
   end if;

   Random_Service.Read (First, Last);
   if Last /= First'Last then
      Ada.Text_IO.Put_Line ("random: short read");
      return;
   end if;

   Random_Service.Read (Second, Last);
   if Last /= Second'Last then
      Ada.Text_IO.Put_Line ("random: short read");
      return;
   end if;

   if First = Second then
      Ada.Text_IO.Put_Line ("random: reads equal");
   else
      Ada.Text_IO.Put_Line ("random: reads differ");
   end if;

   Check_Library;
exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      Ada.Text_IO.Put_Line ("random: unreachable");
end Rose.Core.Random_Test;
