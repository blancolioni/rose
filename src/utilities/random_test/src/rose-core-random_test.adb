with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Interfaces.Objects;

procedure Rose.Core.Random_Test
  (Random_Service : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Sink_Service   : in out
     Rose.Interfaces.Entropy.Sink.Sink_Object'Class)
is
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;

   subtype Page is Ada.Streams.Stream_Element_Array (1 .. 4096);

   First, Second : Page;
   Last          : Ada.Streams.Stream_Element_Offset;
   Seeded        : Boolean;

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
exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      Ada.Text_IO.Put_Line ("random: unreachable");
end Rose.Core.Random_Test;
