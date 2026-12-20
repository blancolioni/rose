--  Aragain, a Z-code interpreter: it plays version 3 stories on the
--  console (#1039, #1288). The Z-machine itself is in core (#1287); this
--  reads the story, seeds the random numbers from the clock, and gives
--  the machine a screen on the console's Terminal.
--
--  Nothing here saves the game. It is the process's memory, which Rose
--  keeps, so a game in progress survives a restart, and the story's save
--  keeps a snapshot in the process too.

with Ada.Streams;
with Ada.Unchecked_Deallocation;

with Rose.Clock;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Words;

with Aragain_Terminals;
with Z_Machine.Execution;

procedure Rose.Core.Games.Aragain
  (Console       : in out Rose.Interfaces.Screens.Terminal
                             .Terminal_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Story         : in out Rose.Interfaces.Files.File.File_Object'Class)
is
   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Rose.Clock and
   --  Ada.Calendar (#1455).

   use type Z_Machine.Address;

   subtype Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;

   Max_Story : constant := 128 * 1024;
   --  The largest version 3 story (standard, section 1.1.4).

   type Byte_Array_Access is access Z_Machine.Byte_Array;
   type Machine_Access is access Z_Machine.Execution.Machine;

   procedure Free is
     new Ada.Unchecked_Deallocation (Z_Machine.Byte_Array, Byte_Array_Access);

   function Load_Story return Byte_Array_Access;
   --  Read the story file into a new array.

   function Seed return Positive;
   --  A seed for the random numbers, from the clock.

   ----------------
   -- Load_Story --
   ----------------

   function Load_Story return Byte_Array_Access is
      use Ada.Streams;
      Size   : constant Natural := Natural (Story.Size);
      Result : Byte_Array_Access;
      Reader : Reader_Class := Story.Open_Reader;
      Buffer : Stream_Element_Array (1 .. 4096);
      Last   : Stream_Element_Offset;
      Next   : Z_Machine.Address := 0;
   begin
      if Size < 64 then
         Reader.Release;
         raise Z_Machine.Machine_Error with
           "this isn't a Z-machine story: it is too short for a header";
      elsif Size > Max_Story then
         Reader.Release;
         raise Z_Machine.Machine_Error with
           "a version 3 story is at most 128 KiB, and this is"
           & Natural'Image (Size) & " bytes";
      end if;

      Result := new Z_Machine.Byte_Array (0 .. Z_Machine.Address (Size) - 1);
      loop
         Reader.Read (Buffer, Last);
         exit when Last < Buffer'First;
         for Item of Buffer (Buffer'First .. Last) loop
            exit when Next > Result'Last;
            Result (Next) := Z_Machine.Byte (Item);
            Next := Next + 1;
         end loop;
      end loop;
      Reader.Release;

      if Next /= Result'Length then
         Free (Result);
         raise Z_Machine.Machine_Error with
           "read" & Z_Machine.Address'Image (Next)
           & " bytes of a story of" & Natural'Image (Size);
      end if;
      return Result;
   end Load_Story;

   ----------
   -- Seed --
   ----------

   function Seed return Positive is
      use type Rose.Words.Word_64;
   begin
      return Positive
        ((Rose.Clock.Realtime xor Rose.Clock.Monotonic)
         mod Rose.Words.Word_64 (Positive'Last - 1)) + 1;
   end Seed;

   Game   : constant Machine_Access := new Z_Machine.Execution.Machine;
   Screen : Aragain_Terminals.Terminal_Screen (Console'Access);

begin
   declare
      Image : Byte_Array_Access := Load_Story;
   begin
      Z_Machine.Execution.Start (Game.all, Image.all, Seed);
      Free (Image);
   end;

   Aragain_Terminals.Start (Screen);
   begin
      Z_Machine.Execution.Run (Game.all, Screen);
   exception
      when Z_Machine.Machine_Error =>
         Aragain_Terminals.Finish (Screen);
         raise;
   end;
   Aragain_Terminals.Finish (Screen);
end Rose.Core.Games.Aragain;
