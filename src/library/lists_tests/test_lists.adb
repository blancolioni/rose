with Ada.Command_Line;
with Ada.Containers.Vectors;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;

with Rose.Lists.Any.Views;
with Rose.Lists.Typed;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Lists_Test;

with Test_Pipes; use Test_Pipes;

procedure Test_Lists is

   --  The tests of Rose.Lists (#140, #1226), on the host: lists through
   --  a pipe in memory that gives a few bytes to each Read.

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;
   use type Interfaces.Integer_64;
   use type Rose.Lists.Field_Kind;

   package Files renames Rose.Interfaces.Core.Files;
   package Test renames Rose.Interfaces.Lists_Test;
   package Any renames Rose.Lists.Any;

   use type Files.File_Info;
   use type Any.Value;

   package File_Lists is
     new Rose.Lists.Typed
       (Element_Type   => Files.File_Info,
        Type_Id        => Files.File_Info_Type_Id,
        Fields         => Files.File_Info_Fields,
        Encoded_Length => Files.Encoded_Length,
        Encode         => Files.Encode,
        Decode         => Files.Decode);

   package Entry_Lists is
     new Rose.Lists.Typed
       (Element_Type   => Test.Entry_Info,
        Type_Id        => Test.Entry_Info_Type_Id,
        Fields         => Test.Entry_Info_Fields,
        Encoded_Length => Test.Encoded_Length,
        Encode         => Test.Encode,
        Decode         => Test.Decode);

   package Located_Lists is
     new Rose.Lists.Typed
       (Element_Type   => Test.Located,
        Type_Id        => Test.Located_Type_Id,
        Fields         => Test.Located_Fields,
        Encoded_Length => Test.Encoded_Length,
        Encode         => Test.Encode,
        Decode         => Test.Decode);

   package Dated_View is
     new Rose.Lists.Any.Views
       (Target         => Test.Dated,
        Fields         => Test.Dated_Fields,
        Encoded_Length => Test.Encoded_Length,
        Encode         => Test.Encode,
        Decode         => Test.Decode);

   Failures : Natural := 0;

   procedure Check (OK : Boolean; Name : String);

   function Info (Name : String; Size : Natural) return Files.File_Info
   is ((Name => To_Unbounded_String (Name),
        Kind => Rose.Interfaces.Files.Directory.Ordinary_File,
        Size => Rose.Interfaces.Core.Units.Bytes (Size)));

   function Same_Bytes (Left, Right : Pipe) return Boolean
   is (Left.Last = Right.Last
       and then Left.Data (1 .. Left.Last) = Right.Data (1 .. Right.Last));

   procedure Write_Files
     (Channel : in out Pipe;
      Names   : String;
      Long    : Boolean := False);
   --  A list of File_Info, one for each letter of Names, whose size is
   --  its position, and one with a 300-letter name after them if Long.

   procedure Write_Located (Channel : in out Pipe);
   --  A list of two Located.

   -----------
   -- Check --
   -----------

   procedure Check (OK : Boolean; Name : String) is
   begin
      if OK then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   -----------------
   -- Write_Files --
   -----------------

   procedure Write_Files
     (Channel : in out Pipe;
      Names   : String;
      Long    : Boolean := False)
   is
      Output : File_Lists.Writer (Channel'Access, 64);
   begin
      for I in Names'Range loop
         Output.Put (Info ((1 => Names (I)), I - Names'First + 1));
      end loop;
      if Long then
         Output.Put (Info ((1 .. 300 => 'x'), 300));
      end if;
      Output.Flush;
   end Write_Files;

   -------------------
   -- Write_Located --
   -------------------

   procedure Write_Located (Channel : in out Pipe) is
      Output : Located_Lists.Writer (Channel'Access, 64);
   begin
      Output.Put
        ((Label => To_Unbounded_String ("first"),
          Where => (File => To_Unbounded_String ("a.adb"), Line => 12),
          Level => -5,
          Flag  => True));
      Output.Put
        ((Label => To_Unbounded_String ("second"),
          Where => (File => To_Unbounded_String ("b.adb"), Line => 40),
          Level => 3,
          Flag  => False));
      Output.Flush;
   end Write_Located;

begin

   ---------------------
   -- Rose.Lists.Typed --
   ---------------------

   --  A hundred records through a small writer and a smaller cursor.

   declare
      Channel : aliased Pipe;
      Output  : File_Lists.Writer (Channel'Access, 64);
      Input   : File_Lists.Cursor (Channel'Access, 32);
      Same    : Boolean := True;
   begin
      for Index in 1 .. 100 loop
         Output.Put (Info ("file" & Natural'Image (Index), Index * 512));
      end loop;
      Output.Flush;

      Input.Start;
      for Index in 1 .. 100 loop
         Same := Same
           and then Input.Has_Element
           and then Input.Element
                      = Info ("file" & Natural'Image (Index), Index * 512);
         Input.Next;
      end loop;
      Check (Same and then not Input.Has_Element, "typed: a hundred records");
   end;

   --  A record longer than both buffers.

   declare
      Channel : aliased Pipe;
      Output  : File_Lists.Writer (Channel'Access, 64);
      Input   : File_Lists.Cursor (Channel'Access, 32);
      Long    : constant Files.File_Info := Info ((1 .. 300 => 'x'), 1);
   begin
      Output.Put (Info ("a", 1));
      Output.Put (Long);
      Output.Put (Info ("b", 2));
      Output.Flush;
      Input.Start;
      Check (Input.Element = Info ("a", 1), "typed: before a long record");
      Input.Next;
      Check (Input.Element = Long, "typed: a long record");
      Input.Next;
      Check (Input.Element = Info ("b", 2), "typed: after a long record");
      Input.Next;
      Check (not Input.Has_Element, "typed: the end after a long record");
   end;

   --  An empty list, and an empty stream.

   declare
      Channel : aliased Pipe;
      Output  : File_Lists.Writer (Channel'Access, 64);
      Input   : File_Lists.Cursor (Channel'Access, 32);
   begin
      Output.Flush;
      Input.Start;
      Check (Channel.Last > 0 and then not Input.Has_Element,
             "typed: an empty list");
   end;

   declare
      Channel : aliased Pipe;
      Input   : File_Lists.Cursor (Channel'Access, 32);
   begin
      Input.Start;
      Check (not Input.Has_Element, "typed: an empty stream");
   end;

   --  A list of another record, and bytes that aren't a list.

   declare
      Channel : aliased Pipe;
      Input   : Entry_Lists.Cursor (Channel'Access, 32);
   begin
      Write_Files (Channel, "a");
      Input.Start;
      Check (False, "typed: another record (expected Format_Error)");
   exception
      when Rose.Lists.Format_Error =>
         Check (True, "typed: another record");
   end;

   declare
      Channel : aliased Pipe;
      Input   : File_Lists.Cursor (Channel'Access, 32);
   begin
      Put_Bytes (Channel, (1 .. 40 => Character'Pos ('t')));
      Input.Start;
      Check (False, "typed: not a list (expected Format_Error)");
   exception
      when Rose.Lists.Format_Error =>
         Check (True, "typed: not a list");
   end;

   --  A list from a program whose Entry_Info has only Name, and from one
   --  whose Entry_Info has a field after Count.

   declare
      use type Test.Entry_Info;
      Probe   : aliased Pipe;
      Channel : aliased Pipe;
      Input   : Entry_Lists.Cursor (Channel'Access, 32);
   begin
      --  The format word and type id of a list of Entry_Info, from an
      --  empty one, and an empty field table.
      declare
         Output : Entry_Lists.Writer (Probe'Access, 64);
      begin
         Output.Flush;
      end;
      Channel.Data (1 .. 12) := Probe.Data (1 .. 12);
      Channel.Last := 12;
      Put_Word (Channel, 0);

      --  Name only: header, "ab".
      Put_Word (Channel, 12 + 1 * 2 ** 24);
      Put_Word (Channel, 2);
      Put_Bytes (Channel, (Character'Pos ('a'), Character'Pos ('b'), 0, 0));

      --  Name, Count, and a word after them.
      Put_Word (Channel, 20 + 3 * 2 ** 24);
      Put_Word (Channel, 2);
      Put_Bytes (Channel, (Character'Pos ('c'), Character'Pos ('d'), 0, 0));
      Put_Word (Channel, 3);
      Put_Word (Channel, 99);

      Input.Start;
      Check (Input.Element = (Name => To_Unbounded_String ("ab"), Count => 7),
             "typed: a record without a field takes its default");
      Input.Next;
      Check (Input.Element = (Name => To_Unbounded_String ("cd"), Count => 3),
             "typed: a record with a field more skips it");
      Input.Next;
      Check (not Input.Has_Element, "typed: the end of an older list");
   end;

   --  A list cut short in the middle of a record.

   declare
      Channel : aliased Pipe;
      Input   : File_Lists.Cursor (Channel'Access, 32);
   begin
      Write_Files (Channel, "a");
      Channel.Last := Channel.Last - 3;
      Input.Start;
      Check (False, "typed: cut short (expected Format_Error)");
   exception
      when Rose.Lists.Format_Error =>
         Check (True, "typed: cut short");
   end;

   -------------------
   -- Rose.Lists.Any --
   -------------------

   --  Fields read through the field table.

   declare
      Channel : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
   begin
      Write_Files (Channel, "bac");
      Input.Start;
      declare
         Name : constant Any.Field := Input.Find ("name");
         Kind : constant Any.Field := Input.Find ("Kind");
         Size : constant Any.Field := Input.Find ("SIZE");
      begin
         Check (Any.Name (Size) = "size"
                and then Any.Kind (Size) = Rose.Lists.Unsigned_Field
                and then Any.Kind (Name) = Rose.Lists.String_Field
                and then Any.Kind (Kind) = Rose.Lists.Enumeration_Field,
                "any: fields found by name");
         Check (Any.To_String (Input.Get (Name)) = "b"
                and then Any.Image (Input.Get (Kind)) = "ordinary_file"
                and then Any.To_Natural (Input.Get (Size)) = 1,
                "any: the first record's fields");
         Input.Next;
         Input.Next;
         Check (Any.To_String (Input.Get (Name)) = "c"
                and then Any.Image (Input.Get (Size)) = "3",
                "any: the third record's fields");
         Input.Next;
         Check (not Input.Has_Element, "any: the end");
      end;
   end;

   --  The record passes through, byte for byte, long records too.

   declare
      Source  : aliased Pipe;
      Copy    : aliased Pipe;
      Input   : Any.Cursor (Source'Access, 32);
      Output  : Any.Writer (Copy'Access, 64);
   begin
      Write_Files (Source, "abcdefghij", Long => True);
      Input.Start;
      Output.Start (Like => Input);
      while Input.Has_Element loop
         Output.Put (Input);
         Input.Next;
      end loop;
      Output.Flush;
      Check (Same_Bytes (Source, Copy), "any: a list passes through");
   end;

   --  Copies kept and written in another order, as sort does.

   declare
      package Element_Vectors is
        new Ada.Containers.Vectors (Positive, Any.Element_Type, Any."=");

      Source  : aliased Pipe;
      Sorted  : aliased Pipe;
      Input   : Any.Cursor (Source'Access, 32);
      Output  : Any.Writer (Sorted'Access, 64);
      Check_C : File_Lists.Cursor (Sorted'Access, 32);
      Items   : Element_Vectors.Vector;
      Ok      : Boolean := True;
   begin
      Write_Files (Source, "pqrs");
      Input.Start;
      declare
         Size : constant Any.Field := Input.Find ("size");

         function Larger (Left, Right : Any.Element_Type) return Boolean
         is (Any.Get (Right, Size) < Any.Get (Left, Size));

         package Sorting is new Element_Vectors.Generic_Sorting (Larger);
      begin
         while Input.Has_Element loop
            Items.Append (Input.Element);
            Input.Next;
         end loop;
         Sorting.Sort (Items);
      end;

      Output.Start (Like => Input);
      for Item of Items loop
         Output.Put (Item);
      end loop;
      Output.Flush;

      Check_C.Start;
      for Expected in reverse 1 .. 4 loop
         Ok := Ok and then Check_C.Has_Element
           and then Natural (Check_C.Element.Size) = Expected;
         Check_C.Next;
      end loop;
      Check (Ok and then not Check_C.Has_Element,
             "any: kept copies written in order of a field");
   end;

   --  An unknown field, and an empty stream.

   declare
      Channel : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
   begin
      Write_Files (Channel, "a");
      Input.Start;
      declare
         Colour : constant Any.Field := Input.Find ("colour");
         pragma Unreferenced (Colour);
      begin
         Check (False, "any: unknown field (expected Unknown_Field)");
      end;
   exception
      when Any.Unknown_Field =>
         Check (True, "any: unknown field");
   end;

   declare
      Channel : aliased Pipe;
      Copy    : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
      Output  : Any.Writer (Copy'Access, 64);
   begin
      Input.Start;
      declare
         Anything : constant Any.Field := Input.Find ("anything");
         pragma Unreferenced (Anything);
      begin
         Output.Start (Like => Input);
         Output.Flush;
         Check (not Input.Has_Element and then Copy.Last = 0,
                "any: an empty stream gives an empty stream");
      end;
   end;

   --  A record in a record, a signed field and a Boolean.

   declare
      Channel : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
   begin
      Write_Located (Channel);
      Input.Start;
      declare
         Line  : constant Any.Field := Input.Find ("where.line");
         File  : constant Any.Field := Input.Find ("WHERE.File");
         Level : constant Any.Field := Input.Find ("level");
         Flag  : constant Any.Field := Input.Find ("flag");
         Where : constant Any.Field := Input.Find ("where");
         First_Level : Any.Value;
      begin
         Check (Any.To_Natural (Input.Get (Line)) = 12
                and then Any.To_String (Input.Get (File)) = "a.adb"
                and then Any.Image (Input.Get (Level)) = "-5"
                and then Any.To_Boolean (Input.Get (Flag)),
                "any: fields in a record, signed and Boolean");
         First_Level := Input.Get (Level);
         Check (Any.Kind (Where) = Rose.Lists.Record_Field,
                "any: a record field's kind");
         begin
            Check (Any.Image (Input.Get (Where)) = "",
                   "any: a record has no value (expected Constraint_Error)");
         exception
            when Constraint_Error =>
               Check (True, "any: a record has no value");
         end;
         Input.Next;
         Check (Any.To_Natural (Input.Get (Line)) = 40
                and then First_Level < Input.Get (Level)
                and then not (Input.Get (Level) < First_Level)
                and then not Any.To_Boolean (Input.Get (Flag)),
                "any: the second record, and signed order");
         begin
            Check (Input.Get (Line) < Input.Get (File),
                   "any: different kinds (expected Constraint_Error)");
         exception
            when Constraint_Error =>
               Check (True, "any: values of different kinds");
         end;
      end;
   end;

   --  Bytes that aren't a list, and a list cut short.

   declare
      Channel : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
   begin
      Put_Bytes (Channel, (1 .. 40 => Character'Pos ('t')));
      Input.Start;
      Check (False, "any: not a list (expected Format_Error)");
   exception
      when Rose.Lists.Format_Error =>
         Check (True, "any: not a list");
   end;

   declare
      Channel : aliased Pipe;
      Input   : Any.Cursor (Channel'Access, 32);
   begin
      Write_Files (Channel, "ab");
      Channel.Last := Channel.Last - 3;
      Input.Start;
      Input.Next;
      Check (False, "any: cut short (expected Format_Error)");
   exception
      when Rose.Lists.Format_Error =>
         Check (True, "any: cut short");
   end;

   -------------------------
   -- Rose.Lists.Any.Views --
   -------------------------

   declare
      use type Test.Dated;

      function Dated (Stamp : Natural; Label : String) return Test.Dated
      is ((Stamp => Stamp, Label => To_Unbounded_String (Label)));

      procedure Try
        (Mapping  : String;
         Expected : Test.Dated;
         Name     : String;
         Located  : Boolean := False);
      --  Read the first record of a list through Mapping.

      ---------
      -- Try --
      ---------

      procedure Try
        (Mapping  : String;
         Expected : Test.Dated;
         Name     : String;
         Located  : Boolean := False)
      is
         Channel : aliased Pipe;
         Input   : Any.Cursor (Channel'Access, 32);
      begin
         if Located then
            Write_Located (Channel);
         else
            declare
               Output : Entry_Lists.Writer (Channel'Access, 64);
            begin
               Output.Put ((Name => To_Unbounded_String ("e"), Count => 9));
               Output.Flush;
            end;
         end if;
         Input.Start;
         Dated_View.Set (Input, Mapping);
         Check (Dated_View.To_Target (Input) = Expected, Name);
      end Try;

   begin
      Try ("Stamp=Count", Dated (9, "none"),
           "views: a field, and a default");
      Try ("Stamp:=5; Label:=""fixed""", Dated (5, "fixed"),
           "views: constants");
      Try (" stamp = where.line ; label = label ", Dated (12, "first"),
           "views: a path into a record", Located => True);
      Try ("Stamp=Missing", Dated (0, "none"),
           "views: a field the record doesn't have keeps its default");
      Try ("", Dated (0, "none"), "views: no fields");

      begin
         Try ("Colour=Count", Dated (0, "none"),
              "views: an unknown field (expected Constraint_Error)");
      exception
         when Constraint_Error =>
            Check (True, "views: an unknown field of the bound");
      end;
   end;

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Lists;
