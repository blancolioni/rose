with Ada.Command_Line;
with Ada.Containers.Vectors;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;
with System.Storage_Elements;

with Rose.Command_Line;
with Rose.Lists.Any.Views;
with Rose.Lists.Appends;
with Rose.Lists.Display;
with Rose.Lists.Renderers;
with Rose.Lists.Schema;
with Rose.Lists.Text;
with Rose.Lists.Typed;
with Rose.Lists.Values;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Lists_Test;

with Test_Code_Points;
with Test_Pipe_Buffers;
with Test_Pipes; use Test_Pipes;

procedure Test_Lists is

   --  The tests of Rose.Lists (#140, #1226), on the host: lists through
   --  a pipe in memory that gives a few bytes to each Read; and the
   --  canonical text of records (idle#118, ADR 0049), and the Image and
   --  Value that idle generates from it.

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

   function Minus_Five (At_Time : Interfaces.Integer_64) return Integer;
   --  A zone five hours behind UTC at every moment, for #2159.

   procedure Check (OK : Boolean; Name : String);

   function Info (Name : String; Size : Natural) return Files.File_Info
   is ((Name => To_Unbounded_String (Name),
        Kind => Rose.Interfaces.Files.Directory.Ordinary_File,
        Size => Rose.Interfaces.Core.Units.Bytes (Size),
        others => <>));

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

   Sample_Path : constant String := "../../../samples/files.list";
   --  The sample list, from this directory, where make runs the tests.

   procedure Write_Sample (Channel : in out Pipe);
   --  The sample list, of Core.Files.File_Info, that a test install's
   --  library has (#1217), for test-boot to show at the prompt: four
   --  files, one with a name longer than the display form shows.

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

   ----------------
   -- Minus_Five --
   ----------------

   function Minus_Five (At_Time : Interfaces.Integer_64) return Integer is
      pragma Unreferenced (At_Time);
   begin
      return -18_000;
   end Minus_Five;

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

   ------------------
   -- Write_Sample --
   ------------------

   procedure Write_Sample (Channel : in out Pipe) is
      use Rose.Interfaces.Files.Directory;
      Output : File_Lists.Writer (Channel'Access, 64);

      function Sample
        (Name : String;
         Kind : File_Kind;
         Size : Natural)
         return Files.File_Info
      is ((Name => To_Unbounded_String (Name),
           Kind => Kind,
           Size => Rose.Interfaces.Core.Units.Bytes (Size),
           others => <>));

   begin
      Output.Put (Sample ("zork1.z3", Ordinary_File, 92_160));
      Output.Put (Sample ("notes.txt", Ordinary_File, 1_234));
      Output.Put (Sample ("samples", Directory, 0));
      Output.Put
        (Sample ("a-file-whose-name-is-longer-than-forty-characters.txt",
                 Ordinary_File, 5_000_000));
      Output.Flush;
   end Write_Sample;

begin
   --  make sample-lists writes the sample list, and does nothing else.

   if Ada.Command_Line.Argument_Count = 2
     and then Ada.Command_Line.Argument (1) = "--write-sample"
   then
      declare
         Channel : aliased Pipe;
         File    : Ada.Streams.Stream_IO.File_Type;
      begin
         Write_Sample (Channel);
         Ada.Streams.Stream_IO.Create
           (File, Ada.Streams.Stream_IO.Out_File,
            Ada.Command_Line.Argument (2));
         Ada.Streams.Stream_IO.Write (File, Channel.Data (1 .. Channel.Last));
         Ada.Streams.Stream_IO.Close (File);
      end;
      return;
   end if;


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

   --  A refused write fails the command, with a message (#2114).

   declare
      Channel : aliased Pipe;
      Output  : File_Lists.Writer (Channel'Access, 64);
   begin
      Channel.Refuse := True;
      Output.Put (Info ("a", 1));
      Output.Flush;
      Check (False, "typed: a refused write (expected Command_Failed)");
   exception
      when Rose.Command_Line.Command_Failed =>
         Check (True, "typed: a refused write");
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

   --  A refused write fails the command, with a message, as sort's to a
   --  record file of another record does (#2114).

   declare
      Source  : aliased Pipe;
      Refuser : aliased Pipe;
      Input   : Any.Cursor (Source'Access, 32);
      Output  : Any.Writer (Refuser'Access, 64);
   begin
      Write_Files (Source, "ab");
      Refuser.Refuse := True;
      Input.Start;
      Output.Start (Like => Input);
      while Input.Has_Element loop
         Output.Put (Input);
         Input.Next;
      end loop;
      Output.Flush;
      Check (False, "any: a refused write (expected Command_Failed)");
   exception
      when Rose.Command_Line.Command_Failed =>
         Check (True, "any: a refused write");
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
      Try ("Stamp => Count; Label := ""arrow""", Dated (9, "arrow"),
           "views: a field as idle writes it (=>)");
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

   --------------------------------------------
   -- Canonical text (ADR 0049, idle#118) --
   --------------------------------------------

   declare
      package Text renames Rose.Lists.Text;
      package Values renames Rose.Lists.Values;
      package SE renames System.Storage_Elements;
      use type SE.Storage_Array;
      use type SE.Storage_Offset;
      use type Test.Located;
      use type Test.Timed;
      use type Rose.Interfaces.Core.Units.Duration;
      use type Interfaces.Unsigned_64;

      LF : constant Character := Character'Val (10);

      function Located_Bytes (Item : Test.Located) return SE.Storage_Array;
      function Entry_Bytes (Item : Test.Entry_Info) return SE.Storage_Array;
      function Timed_Bytes (Item : Test.Timed) return SE.Storage_Array;
      function File_Bytes (Item : Files.File_Info) return SE.Storage_Array;

      function To_Located (Bytes : SE.Storage_Array) return Test.Located;
      function To_Timed (Bytes : SE.Storage_Array) return Test.Timed;
      function To_File (Bytes : SE.Storage_Array) return Files.File_Info;

      function Bytes_Of (Item : String) return String is (Item);

      Located_Table : constant Text.Text_Table :=
        Text.To_Table (Test.Located_Fields);
      Entry_Table   : constant Text.Text_Table :=
        Text.To_Table (Test.Entry_Info_Fields);

      First : constant Test.Located :=
        (Label => To_Unbounded_String ("first"),
         Where => (File => To_Unbounded_String ("a.adb"), Line => 12),
         Level => -5,
         Flag  => True);

      Located_Defaults : constant Test.Located :=
        (Label => Null_Unbounded_String,
         Where => (File => Null_Unbounded_String, Line => 0),
         Level => 0,
         Flag  => False);

      Located_Required : constant String := "label where.file ";

      function Located_Value (Line : String) return Test.Located
      is (To_Located (Text.Value (Located_Table, Line,
                                  Located_Bytes (Located_Defaults),
                                  Located_Required)));

      procedure Refused (Line : String; Name : String);
      --  Check that Line is refused as a Located.

      -----------------
      -- Entry_Bytes --
      -----------------

      function Entry_Bytes (Item : Test.Entry_Info) return SE.Storage_Array
      is
         Result : SE.Storage_Array (1 .. Test.Encoded_Length (Item));
         Last   : SE.Storage_Offset := 0;
      begin
         Test.Encode (Item, Result, Last);
         return Result;
      end Entry_Bytes;

      ----------------
      -- File_Bytes --
      ----------------

      function File_Bytes (Item : Files.File_Info) return SE.Storage_Array
      is
         Result : SE.Storage_Array (1 .. Files.Encoded_Length (Item));
         Last   : SE.Storage_Offset := 0;
      begin
         Files.Encode (Item, Result, Last);
         return Result;
      end File_Bytes;

      -------------------
      -- Located_Bytes --
      -------------------

      function Located_Bytes (Item : Test.Located) return SE.Storage_Array
      is
         Result : SE.Storage_Array (1 .. Test.Encoded_Length (Item));
         Last   : SE.Storage_Offset := 0;
      begin
         Test.Encode (Item, Result, Last);
         return Result;
      end Located_Bytes;

      -------------
      -- Refused --
      -------------

      procedure Refused (Line : String; Name : String) is
      begin
         declare
            Item : constant Test.Located := Located_Value (Line);
            pragma Unreferenced (Item);
         begin
            Check (False, "text: " & Name & " (expected Format_Error)");
         end;
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "text: " & Name);
      end Refused;

      -----------------
      -- Timed_Bytes --
      -----------------

      function Timed_Bytes (Item : Test.Timed) return SE.Storage_Array is
         Result : SE.Storage_Array (1 .. Test.Encoded_Length (Item));
         Last   : SE.Storage_Offset := 0;
      begin
         Test.Encode (Item, Result, Last);
         return Result;
      end Timed_Bytes;

      -------------
      -- To_File --
      -------------

      function To_File (Bytes : SE.Storage_Array) return Files.File_Info is
         Last   : SE.Storage_Offset := Bytes'First - 1;
         Result : Files.File_Info;
      begin
         Files.Decode (Bytes, Last, Result);
         return Result;
      end To_File;

      ----------------
      -- To_Located --
      ----------------

      function To_Located (Bytes : SE.Storage_Array) return Test.Located is
         Last   : SE.Storage_Offset := Bytes'First - 1;
         Result : Test.Located;
      begin
         Test.Decode (Bytes, Last, Result);
         return Result;
      end To_Located;

      --------------
      -- To_Timed --
      --------------

      function To_Timed (Bytes : SE.Storage_Array) return Test.Timed is
         Last   : SE.Storage_Offset := Bytes'First - 1;
         Result : Test.Timed;
      begin
         Test.Decode (Bytes, Last, Result);
         return Result;
      end To_Timed;

      Expected_First : constant String :=
        "{""label"":""first"",""where"":{""file"":""a.adb"",""line"":12},"
        & """level"":-5,""flag"":true}";

   begin
      Check (Text.Image (Located_Table, Located_Bytes (First))
               = Expected_First,
             "text: a record, a record in it, signed and Boolean fields");
      Check (Text.Image (Test.Located_Fields, Located_Bytes (First))
               = Expected_First,
             "text: Image from the field table's bytes");
      Check (Located_Value (Expected_First) = First,
             "text: Value reads what Image writes");
      Check (Located_Value
               (" { ""flag"" : false ," & LF & " ""level"":3,"
                & " ""where"":{""line"":40,""file"":""b.adb""},"
                & " ""label"":""second"" }" & LF)
               = (Label => To_Unbounded_String ("second"),
                  Where => (File => To_Unbounded_String ("b.adb"),
                            Line => 40),
                  Level => 3,
                  Flag  => False),
             "text: members in any order, with whitespace");
      Check (Located_Value
               ("{""label"":""x"",""colour"":[1,{""a"":null},true],"
                & """where"":{""file"":""f"",""depth"":-2.5e3}}")
               = (Label => To_Unbounded_String ("x"),
                  Where => (File => To_Unbounded_String ("f"), Line => 0),
                  Level => 0,
                  Flag  => False),
             "text: unknown members are ignored, missing ones defaulted");
      Check (Located_Value
               ("{""label"":""x"",""where"":{""file"":""f""},"
                & """level"":-9223372036854775808}").Level
               = Interfaces.Integer_64'First,
             "text: the most negative Integer_64");

      Refused ("{""where"":{""file"":""f""}}", "a required field is missing");
      Refused ("{""label"":""x"",""where"":{}}",
               "a required field of a record in it is missing");
      Refused ("{""label"":""x"",""label"":""y"",""where"":{""file"":""f""}}",
               "a member given twice");
      Refused ("{""label"":""x"",""where"":{""file"":""f""},""level"":""3""}",
               "a string for a number");
      Refused ("{""label"":""x"",""where"":{""file"":""f""},""flag"":1}",
               "a number for a Boolean");
      Refused ("{""label"":5,""where"":{""file"":""f""}}",
               "a number for a string");
      Refused ("{""label"":""x"",""where"":""f""}",
               "a string for a record");
      Refused ("{""label"":""x"",""where"":{""file"":""f""},"
               & """level"":9223372036854775808}",
               "a number out of range");
      Refused ("{""label"":""x"",""where"":{""file"":""f"",""line"":-1}}",
               "a negative number for an unsigned field");
      Refused ("{""label"":""x"",""where"":{""file"":""f"",""line"":1.5}}",
               "a number with a fraction");
      Refused ("{""label"":""x"",""where"":{""file"":""f"",""line"":1e3}}",
               "a number with an exponent");
      Refused ("{""label"":""x"",""where"":{""file"":""f"",""line"":012}}",
               "a number with a leading zero");
      Refused ("{""label"":""x"",""where"":{""file"":""f""}} x",
               "text after the record");
      Refused ("{""label"":""x"",""where"":{""file"":""f""}",
               "a record with no end");
      Refused ("{""label"":""\ud800"",""where"":{""file"":""f""}}",
               "a lone surrogate");
      Refused ("{""label"":""a" & Character'Val (16#FF#)
               & """,""where"":{""file"":""f""}}",
               "a string that isn't UTF-8");
      Refused ("{""label"":""a" & Character'Val (9)
               & """,""where"":{""file"":""f""}}",
               "a raw control character in a string");

      --  Strings.

      declare
         Awkward : constant String :=
           "q""b\t" & Character'Val (9) & LF & Character'Val (1)
           & Character'Val (16#C3#) & Character'Val (16#A9#)
           & Character'Val (16#CE#) & Character'Val (16#BB#) & "/";
         Item    : Test.Located := First;
      begin
         Item.Label := To_Unbounded_String (Awkward);
         Check (Text.Image (Located_Table, Located_Bytes (Item))
                  = "{""label"":""q\""b\\t\t\n\u0001"
                    & Character'Val (16#C3#) & Character'Val (16#A9#)
                    & Character'Val (16#CE#) & Character'Val (16#BB#)
                    & "/"",""where"":{""file"":""a.adb"",""line"":12},"
                    & """level"":-5,""flag"":true}",
                "text: escapes, and UTF-8 as it is");
         Check (Located_Value (Text.Image (Located_Table,
                                           Located_Bytes (Item)))
                  = Item,
                "text: escapes read back");

         Item.Label := To_Unbounded_String
           ("a" & Character'Val (16#FF#) & Character'Val (16#C3#) & "b");
         Check (Text.Image (Located_Table, Located_Bytes (Item))
                  (1 .. 19)
                  = "{""label"":""a"
                    & Character'Val (16#EF#) & Character'Val (16#BF#)
                    & Character'Val (16#BD#)
                    & Character'Val (16#EF#) & Character'Val (16#BF#)
                    & Character'Val (16#BD#) & "b""",
                "text: bytes that aren't UTF-8 are U+FFFD");

         Check (To_Unbounded_String
                  (Bytes_Of
                     (To_String
                        (Located_Value
                           ("{""label"":""é😀\/A"","
                            & """where"":{""file"":""f""}}").Label)))
                  = To_Unbounded_String
                      (Character'Val (16#C3#) & Character'Val (16#A9#)
                       & Character'Val (16#F0#) & Character'Val (16#9F#)
                       & Character'Val (16#98#) & Character'Val (16#80#)
                       & "/A"),
                "text: \u escapes and a surrogate pair");
      end;

      --  Enumerations.

      declare
         Item : constant Files.File_Info := Info ("main.adb", 4096);
      begin
         Check (Text.Image (Files.File_Info_Fields, File_Bytes (Item))
                  = "{""name"":""main.adb"",""kind"":""ordinary_file"","
                    & """size"":4096,""created"":0,""modified"":0}",
                "text: an enumeration and a unit type");
         Check (To_File
                  (Text.Value
                     (Text.To_Table (Files.File_Info_Fields),
                      "{""name"":""main.adb"",""kind"":""Ordinary_File"","
                      & """size"":4096,""created"":0,""modified"":0}"))
                  = Item,
                "text: an enumeration literal in any case, no defaults");
         begin
            Check (To_File
                     (Text.Value
                        (Text.To_Table (Files.File_Info_Fields),
                         "{""name"":""x"",""kind"":""socket"",""size"":0,"
                         & """created"":0,""modified"":0}"))
                     = Item,
                   "text: an unknown literal (expected Format_Error)");
         exception
            when Rose.Lists.Format_Error =>
               Check (True, "text: an unknown enumeration literal");
         end;
      end;

      --  Unit types, and a type derived from Integer_64 (idle#118).

      declare
         Item : constant Test.Timed :=
           (Name  => To_Unbounded_String ("t"),
            Size  => 4096,
            Taken => -1_500_000_000,
            Stamp => 1_764_403_200_000_000_000);
         Line : constant String :=
           "{""name"":""t"",""size"":4096,""taken"":-1500000000,"
           & """stamp"":1764403200000000000}";
      begin
         Check (Text.Image (Test.Timed_Fields, Timed_Bytes (Item)) = Line,
                "text: units are plain numbers; a negative Duration");
         Check (To_Timed (Text.Value (Text.To_Table (Test.Timed_Fields),
                                      Line))
                  = Item,
                "text: unit types read back");
      end;

      --  Without defaults, every field is required.

      begin
         Check (Entry_Bytes ((To_Unbounded_String ("x"), 7)) =
                  Text.Value (Entry_Table, "{""name"":""x""}"),
                "text: no defaults (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "text: no defaults: a missing field is refused");
      end;
      Check (Text.Value (Entry_Table, "{""name"":""x""}",
                         Entry_Bytes ((Null_Unbounded_String, 7)), "name ")
               = Entry_Bytes ((To_Unbounded_String ("x"), 7)),
             "text: a default from the default record");

      --  Single values.

      Check (Values.Unsigned_Image (Interfaces.Unsigned_64'Last)
               = "18446744073709551615",
             "text: the largest Unsigned_64");
      Check (Values.Signed_Image (Interfaces.Integer_64'First)
               = "-9223372036854775808",
             "text: the most negative Integer_64, alone");
      Check (Values.Signed_Image (0) = "0", "text: zero");
      Check (Values.String_Image ("a""b") = """a\""b""",
             "text: a string alone");
      Check (Values.Unsigned_Value (" 42 ") = 42, "text: a number alone");
      Check (Values.Signed_Value ("-0") = 0, "text: minus zero");
      Check (Values.Literal_Image (0, "plain directory link") = """plain"""
               and then Values.Literal_Image (2, "plain directory link")
                          = """link""",
             "text: a literal's image");
      Check (Values.Literal_Position (" ""Directory"" ",
                                      "plain directory link") = 1
               and then Values.Literal_Position ("""link""",
                                                 "plain directory link")
                          = 2,
             "text: a literal's position, in any case");
      begin
         Check (Values.Literal_Position ("""socket""", "plain link") = 0,
                "text: an unknown literal (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "text: an unknown literal, alone");
      end;
      Check (Values.String_Value (" ""a\nb"" ") = "a" & LF & "b",
             "text: a string value alone");
      begin
         Check (Values.Unsigned_Value ("-1") = 0,
                "text: a negative Unsigned_Value (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "text: a negative Unsigned_Value");
      end;
   end;

   ------------------------------------------------
   -- Generated Image and Value (idle#118) --
   ------------------------------------------------

   declare
      package Units renames Rose.Interfaces.Core.Units;
      package Directory renames Rose.Interfaces.Files.Directory;
      use type Test.Located;
      use type Units.Bytes;
      use type Units.Duration;
      use type Directory.File_Kind;

      Item : constant Test.Located :=
        (Label => To_Unbounded_String ("first"),
         Where => (File => To_Unbounded_String ("a.adb"), Line => 12),
         Level => -5,
         Flag  => True);
      Line : constant String :=
        "{""label"":""first"",""where"":{""file"":""a.adb"",""line"":12},"
        & """level"":-5,""flag"":true}";

      function Located_Value (Text : String) return Test.Located
      is (Test.Value (Text));
   begin
      Check (Test.Image (Item) = Line, "generated: a record's Image");
      Check (Located_Value (Line) = Item, "generated: a record's Value");
      Check (Located_Value
               ("{""label"":""x"",""where"":{""file"":""f""}}")
               = (Label => To_Unbounded_String ("x"),
                  Where => (File => To_Unbounded_String ("f"), Line => 0),
                  Level => 0,
                  Flag  => False),
             "generated: Value gives missing fields their defaults");
      begin
         Check (Located_Value ("{""where"":{""file"":""f""}}") = Item,
                "generated: a required field (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "generated: Value refuses a missing label");
      end;

      Check (Files.Image (Info ("main.adb", 4096))
               = "{""name"":""main.adb"",""kind"":""ordinary_file"","
                 & """size"":4096,""created"":0,""modified"":0}",
             "generated: File_Info's Image");

      --  A File_Info written before Created and Modified were added
      --  (#1334) reads back with both at their default, 0 (ADR 0048,
      --  section 4, #1402).

      Check (Files.Value
               ("{""name"":""main.adb"",""kind"":""ordinary_file"","
                & """size"":4096}")
               = Info ("main.adb", 4096),
             "generated: an older File_Info reads back, its times 0");

      Check (Directory.Image (Directory.Ordinary_File) = """ordinary_file""",
             "generated: an enumeration's Image");
      Check (Directory.File_Kind'(Directory.Value (" ""Directory"" "))
               = Directory.Directory,
             "generated: an enumeration's Value, in any case");
      begin
         Check (Directory.File_Kind'(Directory.Value ("""socket"""))
                  = Directory.Directory,
                "generated: an unknown literal (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "generated: an enumeration's Value refuses one");
      end;

      Check (Units.Image (Units.Bytes (4096)) = "4096"
               and then Units.Image (Units.Duration (-1_500)) = "-1500",
             "generated: unit types' Image");
      Check (Units.Bytes'(Units.Value (" 4096 ")) = 4096
               and then Units.Duration'(Units.Value ("-1500")) = -1_500,
             "generated: unit types' Value");
      begin
         Check (Units.Bytes'(Units.Value ("-1")) = 0,
                "generated: a negative size (expected Format_Error)");
      exception
         when Rose.Lists.Format_Error =>
            Check (True, "generated: a unit type's Value refuses one");
      end;
   end;

   -----------------------
   -- Rose.Lists.Schema --
   -----------------------

   --  A list held whole, as the records command holds a record file (ADR
   --  0047, section 5): its header's record, and values found in place,
   --  through a record in a record.

   declare
      package Schema renames Rose.Lists.Schema;
      package SE renames System.Storage_Elements;
      use type Interfaces.Unsigned_64;
      use type SE.Storage_Offset;
      Channel : aliased Pipe;
   begin
      Write_Located (Channel);
      declare
         Bytes  : SE.Storage_Array (1 .. SE.Storage_Offset (Channel.Last));
         Header : SE.Storage_Offset;
         Item   : Schema.Schema;
         Start  : SE.Storage_Offset;
         Length : SE.Storage_Offset;
      begin
         for I in Bytes'Range loop
            Bytes (I) :=
              SE.Storage_Element
                (Channel.Data (Ada.Streams.Stream_Element_Offset (I)));
         end loop;
         Header := Schema.Header_Length (Bytes (1 .. Schema.Header_Prefix));
         Item := Schema.Read (Bytes (1 .. Header));
         Check (Item.Type_Id = Interfaces.Unsigned_64 (Test.Located_Type_Id)
                and then Item.Value_Count = 5
                and then Item.Value_Name (1) = "label"
                and then Item.Value_Name (2) = "where.file"
                and then Item.Value_Name (3) = "where.line"
                and then Item.Value_Name (4) = "level"
                and then Item.Value_Kind (4) = Rose.Lists.Signed_Field
                and then Item.Value_Kind (5) = Rose.Lists.Boolean_Field,
                "schema: a record's values, by dotted path");

         Start := Header + 1;
         Length := Schema.Record_Length (Bytes (Start .. Bytes'Last));
         declare
            Row : SE.Storage_Array renames
              Bytes (Start .. Start + Length - 1);
         begin
            Check (Item.Get_String (1, Row) = "first"
                   and then Item.Get_String (2, Row) = "a.adb"
                   and then Item.Get_Unsigned (3, Row) = 12
                   and then Item.Get_Signed (4, Row) = -5
                   and then Item.Get_Boolean (5, Row),
                   "schema: the first record's values");
            begin
               Check (Item.Get_Boolean (1, Row),
                      "schema: a string as a Boolean "
                      & "(expected Constraint_Error)");
            exception
               when Constraint_Error =>
                  Check (True, "schema: a value of another kind fails");
            end;
         end;

         Start := Start + Length;
         Length := Schema.Record_Length (Bytes (Start .. Bytes'Last));
         Check (Start + Length - 1 = Bytes'Last
                and then Item.Get_Signed
                  (4, Bytes (Start .. Bytes'Last)) = 3
                and then not Item.Get_Boolean
                  (5, Bytes (Start .. Bytes'Last)),
                "schema: the second record ends the list");

         begin
            Header := Schema.Header_Length (Bytes (5 .. 20));
            Check (False, "schema: not a list (expected Format_Error)");
         exception
            when Rose.Lists.Format_Error =>
               Check (True, "schema: bytes that aren't a list fail");
         end;
      end;
   end;

   --  The display form (ADR 0049, section 6; #1217).

   declare
      package Display renames Rose.Lists.Display;
      use type Rose.Interfaces.Core.Units.Duration;
      package Schema renames Rose.Lists.Schema;
      package SE renames System.Storage_Elements;
      package Timed_Lists is
        new Rose.Lists.Typed
          (Element_Type   => Test.Timed,
           Type_Id        => Test.Timed_Type_Id,
           Fields         => Test.Timed_Fields,
           Encoded_Length => Test.Encoded_Length,
           Encode         => Test.Encode,
           Decode         => Test.Decode);
      Ellipsis : constant String :=
        Character'Val (16#E2#) & Character'Val (16#80#)
        & Character'Val (16#A6#);
      Micro    : constant String :=
        Character'Val (16#C2#) & Character'Val (16#B5#);
      Unix     : constant String := "1970-01-01T00:00:00Z";
   begin
      Check (Display.Scaled (4096, "B", Rose.Lists.Binary) = "4.0 KiB"
             and then Display.Scaled (15_360, "B", Rose.Lists.Binary)
                        = "15 KiB"
             and then Display.Scaled (1023, "B", Rose.Lists.Binary)
                        = "1023 B",
             "display: binary prefixes");
      Check (Display.Scaled (1_500_000_000, "ns", Rose.Lists.Decimal)
               = "1.5 s"
             and then Display.Scaled (250_000_000, "ns", Rose.Lists.Decimal)
                        = "250 ms"
             and then Display.Scaled (2_500, "ns", Rose.Lists.Decimal)
                        = "2.5 " & Micro & "s"
             and then Display.Scaled (999, "ns", Rose.Lists.Decimal)
                        = "999 ns",
             "display: decimal prefixes, from the unit's own");
      Check (Display.Scaled (999_999, "B", Rose.Lists.Decimal) = "1.0 MB"
             and then Display.Scaled (9_960, "B", Rose.Lists.Decimal)
                        = "10 kB",
             "display: rounding moves to the next figure or prefix");
      Check (Display.Scaled (7, "B", Rose.Lists.No_Prefixes) = "7 B"
             and then Display.Scaled (5, "", Rose.Lists.Decimal) = "5"
             and then Display.Scaled (5_000, "m", Rose.Lists.Decimal)
                        = "5.0 km",
             "display: no prefixes, no unit, a one-letter unit");
      Check (Display.Scaled
               (Interfaces.Unsigned_64'Last, "B", Rose.Lists.Binary)
               = "16 EiB",
             "display: the largest count");

      Check (Display.Moment (1_764_403_200_000_000_000, "ns", Unix)
               = "2025-11-29 08:00:00"
             and then Display.Moment (-1, "s", Unix)
                        = "1969-12-31 23:59:59"
             and then Display.Moment
               (3_661_000, "ms", "2000-02-29T00:00:00Z")
                        = "2000-02-29 01:01:01",
             "display: moments as UTC dates");
      Check (Display.Moment (5, "m", Unix) = "5 m"
             and then Display.Moment (0, "ns", "1970-01-01") = "0 ns",
             "display: a moment that isn't one is a number");

      --  A cell's moments are as short as Now allows (#1403). Now is
      --  2025-11-29 12:00:00 UTC.

      declare
         Now  : constant Interfaces.Integer_64 :=
           (1_764_403_200 + 4 * 3_600) * 1_000_000_000;
         Day  : constant Interfaces.Integer_64 := 86_400 * 1_000_000_000;
         Moment : constant Interfaces.Integer_64 :=
           1_764_403_200_000_000_000;
         --  2025-11-29 08:00:00 UTC.
      begin
         Check (Display.Short_Moment (Moment, "ns", Unix, Now) = "08:00"
                and then Display.Short_Moment
                  (Moment + 15 * Day, "ns", Unix, Now) = "12-14 08:00",
                "display: a moment on Now's date is its time");
         Check (Display.Short_Moment
                  (Moment - 8 * 3_600 * 1_000_000_000 - 1, "ns", Unix, Now)
                  = "11-28 23:59"
                and then Display.Short_Moment
                  (Moment - 30 * Day, "ns", Unix, Now) = "10-30 08:00",
                "display: a moment earlier in Now's year has no year");
         Check (Display.Short_Moment (1, "ns", Unix, Now) = "1970-01-01"
                and then Display.Short_Moment
                  (Moment + 40 * Day, "ns", Unix, Now) = "2026-01-08",
                "display: a moment in another year is its date");
         Check (Display.Short_Moment (0, "ns", Unix, Now) = "unknown"
                and then Display.Short_Moment (0, "ns", Unix) = "unknown"
                and then Display.Moment (0, "ns", Unix)
                           = "1970-01-01 00:00:00",
                "display: a moment of 0 is unknown, but not in full");
         Check (Display.Short_Moment (Moment, "ns", Unix) = "2025-11-29 08:00"
                and then Display.Short_Moment
                  (Moment, "ns", Unix, Display.No_Now) = "2025-11-29 08:00",
                "display: without Now, a moment is its date and time");
         Check (Display.Short_Moment (5, "m", Unix, Now) = "5 m",
                "display: a short moment that isn't one is a number");
         Check (Display.Short_Moment
                  (Moment, "ns", Unix, Now, Minus_Five'Unrestricted_Access)
                  = "03:00"
                and then Display.Short_Moment
                  (Moment - 8 * 3_600 * 1_000_000_000, "ns", Unix, Now,
                   Minus_Five'Unrestricted_Access) = "11-28 19:00"
                and then Display.Short_Moment
                  (Moment, "ns", Unix, Display.No_Now,
                   Minus_Five'Unrestricted_Access) = "2025-11-29 03:00",
                "display: a moment in a zone, and Now's date in it (#2159)");
      end;

      Check (Display.Width ("a" & Micro & "s") = 3
             and then Display.Cut ((1 .. 40 => 'x')) = (1 .. 40 => 'x')
             and then Display.Cut ((1 .. 41 => 'x'))
                        = (1 .. 39 => 'x') & Ellipsis
             and then Display.Width (Display.Cut ((1 .. 50 => 'x'))) = 40,
             "display: widths are characters, and long text is cut");

      declare
         Channel : aliased Pipe;
      begin
         declare
            Output : Timed_Lists.Writer (Channel'Access, 64);
         begin
            Output.Put
              ((Name  => To_Unbounded_String ("t"),
                Size  => 4096,
                Taken => -1_500_000_000,
                Stamp => 1_764_403_200_000_000_000));
            Output.Put
              ((Name  => To_Unbounded_String ("longer" & ASCII.HT & "name"),
                Size  => 512,
                Taken => 250_000_000,
                Stamp => 0));
            Output.Flush;
         end;

         declare
            use type SE.Storage_Offset;
            Bytes  : SE.Storage_Array
              (1 .. SE.Storage_Offset (Channel.Last));
            Header : SE.Storage_Offset;
            Start  : SE.Storage_Offset;
            Length : SE.Storage_Offset;
            Table  : Display.Table;
         begin
            for I in Bytes'Range loop
               Bytes (I) :=
                 SE.Storage_Element
                   (Channel.Data (Ada.Streams.Stream_Element_Offset (I)));
            end loop;
            Header :=
              Schema.Header_Length (Bytes (1 .. Schema.Header_Prefix));
            Table.Start (Bytes (1 .. Header));
            Start := Header + 1;
            while Start <= Bytes'Last loop
               Length := Schema.Record_Length (Bytes (Start .. Bytes'Last));
               Table.Add (Bytes (Start .. Start + Length - 1));
               Start := Start + Length;
            end loop;

            Check (Table.Line_Count = 3
                   and then Table.Line (1)
                     = "name       " & "  " & "   size" & "  " & " taken"
                       & "  " & "stamp"
                   and then Table.Line (2)
                     = "t          " & "  " & "4.0 KiB" & "  " & "-1.5 s"
                       & "  " & "2025-11-29 08:00"
                   and then Table.Line (3)
                     = "longer name" & "  " & "  512 B" & "  " & "250 ms"
                       & "  " & "unknown",
                   "display: a table, numbers right-aligned");
            if Table.Line_Count = 3 then
               for I in 1 .. 3 loop
                  Ada.Text_IO.Put_Line ("  [" & Table.Line (I) & "]");
               end loop;
            end if;

            --  With Now, 2025-11-29 12:00:00 UTC, the same rows' times
            --  are shorter (#1403).

            declare
               Short : Display.Table;
            begin
               Short.Set_Now ((1_764_403_200 + 4 * 3_600) * 1_000_000_000);
               Short.Start (Bytes (1 .. Header));
               Start := Header + 1;
               while Start <= Bytes'Last loop
                  Length :=
                    Schema.Record_Length (Bytes (Start .. Bytes'Last));
                  Short.Add (Bytes (Start .. Start + Length - 1));
                  Start := Start + Length;
               end loop;

               Check (Short.Line_Count = 3
                      and then Short.Line (1)
                        = "name       " & "  " & "   size" & "  "
                          & " taken" & "  " & "stamp"
                      and then Short.Line (2)
                        = "t          " & "  " & "4.0 KiB" & "  "
                          & "-1.5 s" & "  " & "08:00"
                      and then Short.Line (3)
                        = "longer name" & "  " & "  512 B" & "  "
                          & "250 ms" & "  " & "unknown",
                      "display: a table with Now");
               if Short.Line_Count = 3 then
                  for I in 1 .. 3 loop
                     Ada.Text_IO.Put_Line ("  [" & Short.Line (I) & "]");
                  end loop;
               end if;
            end;

            --  In a zone five hours behind UTC, the stamp is earlier and
            --  the table names the zone on a last line; "UTC" or no name
            --  adds no line (#2159).

            declare
               Zoned : Display.Table;
               Plain : Display.Table;
            begin
               Zoned.Set_Zone
                 (Minus_Five'Unrestricted_Access, "America/New_York");
               Plain.Set_Zone (null, "UTC");
               Zoned.Start (Bytes (1 .. Header));
               Plain.Start (Bytes (1 .. Header));
               Start := Header + 1;
               while Start <= Bytes'Last loop
                  Length :=
                    Schema.Record_Length (Bytes (Start .. Bytes'Last));
                  Zoned.Add (Bytes (Start .. Start + Length - 1));
                  Plain.Add (Bytes (Start .. Start + Length - 1));
                  Start := Start + Length;
               end loop;

               Check (Zoned.Line_Count = 4
                      and then Zoned.Line (2)
                        = "t          " & "  " & "4.0 KiB" & "  "
                          & "-1.5 s" & "  " & "2025-11-29 03:00"
                      and then Zoned.Line (4)
                        = "times in America/New_York"
                      and then Plain.Line_Count = 3
                      and then Plain.Line (2) = Table.Line (2),
                      "display: a table in a zone names it");
               for I in 1 .. Zoned.Line_Count loop
                  Ada.Text_IO.Put_Line ("  [" & Zoned.Line (I) & "]");
               end loop;
            end;

            --  Columns chosen by name (#1403): some, in another order,
            --  whatever their case and the spaces around them.

            declare
               function Chosen
                 (Columns : String;
                  Lenient : Boolean := False)
                  return Display.Table;
               --  The table of the same rows with Columns.

               procedure Refused (Columns : String);
               --  Check that Columns are refused.

               ------------
               -- Chosen --
               ------------

               function Chosen
                 (Columns : String;
                  Lenient : Boolean := False)
                  return Display.Table
               is
                  Result : Display.Table;
                  First  : SE.Storage_Offset := Header + 1;
                  Size   : SE.Storage_Offset;
               begin
                  Result.Start (Bytes (1 .. Header), Columns, Lenient);
                  while First <= Bytes'Last loop
                     Size :=
                       Schema.Record_Length (Bytes (First .. Bytes'Last));
                     Result.Add (Bytes (First .. First + Size - 1));
                     First := First + Size;
                  end loop;
                  return Result;
               end Chosen;

               -------------
               -- Refused --
               -------------

               procedure Refused (Columns : String) is
               begin
                  declare
                     Table : constant Display.Table := Chosen (Columns);
                     pragma Unreferenced (Table);
                  begin
                     Check (False, "display: columns '" & Columns
                            & "' (expected Column_Error)");
                  end;
               exception
                  when Display.Column_Error =>
                     Check (True, "display: columns '" & Columns
                            & "' are refused");
               end Refused;

               Part : constant Display.Table := Chosen (" SIZE , name");
               Both : constant Display.Table := Chosen ("name,name");
               All_Of : constant Display.Table := Chosen ("  ");
            begin
               Check (Part.Line_Count = 3
                      and then Part.Line (1) = "   size" & "  " & "name"
                      and then Part.Line (2) = "4.0 KiB" & "  " & "t"
                      and then Part.Line (3)
                                 = "  512 B" & "  " & "longer name",
                      "display: chosen columns, in their order");
               Check (Both.Line (1) = "name       " & "  " & "name"
                      and then Both.Line (2) = "t          " & "  " & "t",
                      "display: a column given twice is shown twice");
               Check (All_Of.Line (1) = Table.Line (1)
                      and then All_Of.Line (3) = Table.Line (3),
                      "display: no columns are all of them");

               Refused ("nope");
               Refused ("name,");
               Refused ("name,,size");
               Refused ("nam");

               --  A record's default columns are lenient: a field that
               --  the list lacks, or an empty name, is passed over, and
               --  if none is left, every field is shown.

               declare
                  Skipped : constant Display.Table :=
                    Chosen ("size,colour,,name", Lenient => True);
                  None    : constant Display.Table :=
                    Chosen ("colour,shade", Lenient => True);
               begin
                  Check (Skipped.Line (1) = Part.Line (1)
                         and then Skipped.Line (3) = Part.Line (3),
                         "display: lenient columns pass over a missing"
                         & " field");
                  Check (None.Line (1) = Table.Line (1)
                         and then None.Line (2) = Table.Line (2),
                         "display: lenient columns that are all missing"
                         & " show every field");
               end;
            end;
         end;
      end;
   end;

   --  The committed sample list is what Write_Sample writes now, so it
   --  changes when Core.Files.File_Info does.

   declare
      Channel : aliased Pipe;
      File    : Ada.Streams.Stream_IO.File_Type;
   begin
      Write_Sample (Channel);
      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Sample_Path);
      declare
         Size  : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset
             (Ada.Streams.Stream_IO.Size (File));
         Bytes : Ada.Streams.Stream_Element_Array (1 .. Size);
         Last  : Ada.Streams.Stream_Element_Offset;
      begin
         Ada.Streams.Stream_IO.Read (File, Bytes, Last);
         Ada.Streams.Stream_IO.Close (File);
         Check (Last = Channel.Last
                and then Bytes (1 .. Last) = Channel.Data (1 .. Channel.Last),
                "sample: samples/files.list is current"
                & " (make sample-lists writes it)");
      end;
   exception
      when Ada.Streams.Stream_IO.Name_Error =>
         Check (False, "sample: no samples/files.list"
                & " (make sample-lists writes it)");
   end;

   --  A list appended to a list of the same record (#1755): a writer's
   --  bytes go through Rose.Lists.Appends.Match as File_Store's writer
   --  gives them, in three pieces cut at every pair of places, so that
   --  the header ends in each of them, inside its field table or not,
   --  and only the records are kept. A list of another record, one of
   --  the same record with another field table, and bytes that aren't a
   --  list are refused, wherever they are cut.

   declare
      use type Ada.Streams.Stream_Element;
      use type Rose.Lists.Appends.Header_Match;

      Target  : aliased Pipe;
      Same    : aliased Pipe;
      Other   : aliased Pipe;
      Changed : aliased Pipe;

      Text : constant Ada.Streams.Stream_Element_Array (1 .. 6) :=
        (104, 101, 108, 108, 111, 10);

      procedure Append
        (Header     : Ada.Streams.Stream_Element_Array;
         Incoming   : Ada.Streams.Stream_Element_Array;
         First_Cut  : Ada.Streams.Stream_Element_Offset;
         Second_Cut : Ada.Streams.Stream_Element_Offset;
         Output     : out Ada.Streams.Stream_Element_Array;
         Last       : out Ada.Streams.Stream_Element_Offset;
         Refused    : out Boolean);
      --  What a writer that appends Incoming to a list whose header is
      --  Header keeps of it, in Output (1 .. Last), when it is written in
      --  three pieces: up to First_Cut, up to Second_Cut, and the rest.
      --  Refused if Match refused it.

      function Cuts_Kept
        (Header   : Ada.Streams.Stream_Element_Array;
         Incoming : Ada.Streams.Stream_Element_Array;
         Records  : Ada.Streams.Stream_Element_Array)
         return Boolean;
      --  Whether Append keeps Records of Incoming, wherever it is cut.

      function Cuts_Refused
        (Header   : Ada.Streams.Stream_Element_Array;
         Incoming : Ada.Streams.Stream_Element_Array)
         return Boolean;
      --  Whether Append refuses Incoming, wherever it is cut.

      ------------
      -- Append --
      ------------

      procedure Append
        (Header     : Ada.Streams.Stream_Element_Array;
         Incoming   : Ada.Streams.Stream_Element_Array;
         First_Cut  : Ada.Streams.Stream_Element_Offset;
         Second_Cut : Ada.Streams.Stream_Element_Offset;
         Output     : out Ada.Streams.Stream_Element_Array;
         Last       : out Ada.Streams.Stream_Element_Offset;
         Refused    : out Boolean)
      is
         Pending : Ada.Streams.Stream_Element_Array (1 .. Incoming'Length);
         Held    : Ada.Streams.Stream_Element_Offset := 0;
         Done    : Boolean := False;

         procedure Write (Data : Ada.Streams.Stream_Element_Array);
         --  As File_Store's Write_List.

         -----------
         -- Write --
         -----------

         procedure Write (Data : Ada.Streams.Stream_Element_Array) is
         begin
            if Refused then
               return;
            elsif Done then
               Output (Last + 1 .. Last + Data'Length) := Data;
               Last := Last + Data'Length;
               return;
            end if;

            Pending (Held + 1 .. Held + Data'Length) := Data;
            Held := Held + Data'Length;
            case Rose.Lists.Appends.Match (Header, Pending (1 .. Held)) is
               when Rose.Lists.Appends.Partial =>
                  null;
               when Rose.Lists.Appends.Matched =>
                  Done := True;
                  Output (Last + 1 .. Last + Held - Header'Length) :=
                    Pending (Header'Length + 1 .. Held);
                  Last := Last + Held - Header'Length;
               when Rose.Lists.Appends.Different =>
                  Refused := True;
            end case;
         end Write;

      begin
         Last := 0;
         Refused := False;
         Write (Incoming (Incoming'First .. First_Cut));
         Write (Incoming (First_Cut + 1 .. Second_Cut));
         Write (Incoming (Second_Cut + 1 .. Incoming'Last));
      end Append;

      ---------------
      -- Cuts_Kept --
      ---------------

      function Cuts_Kept
        (Header   : Ada.Streams.Stream_Element_Array;
         Incoming : Ada.Streams.Stream_Element_Array;
         Records  : Ada.Streams.Stream_Element_Array)
         return Boolean
      is
         Output  : Ada.Streams.Stream_Element_Array (1 .. Incoming'Length);
         Last    : Ada.Streams.Stream_Element_Offset;
         Refused : Boolean;
      begin
         for First_Cut in 0 .. Incoming'Last loop
            for Second_Cut in First_Cut .. Incoming'Last loop
               Append (Header, Incoming, First_Cut, Second_Cut,
                       Output, Last, Refused);
               if Refused or else Output (1 .. Last) /= Records then
                  return False;
               end if;
            end loop;
         end loop;
         return True;
      end Cuts_Kept;

      ------------------
      -- Cuts_Refused --
      ------------------

      function Cuts_Refused
        (Header   : Ada.Streams.Stream_Element_Array;
         Incoming : Ada.Streams.Stream_Element_Array)
         return Boolean
      is
         Output  : Ada.Streams.Stream_Element_Array (1 .. Incoming'Length);
         Last    : Ada.Streams.Stream_Element_Offset;
         Refused : Boolean;
      begin
         for First_Cut in 0 .. Incoming'Last loop
            for Second_Cut in First_Cut .. Incoming'Last loop
               Append (Header, Incoming, First_Cut, Second_Cut,
                       Output, Last, Refused);
               if not Refused or else Last /= 0 then
                  return False;
               end if;
            end loop;
         end loop;
         return True;
      end Cuts_Refused;

   begin
      Write_Files (Target, "ab");
      Write_Files (Same, "cde");
      Write_Located (Other);
      Write_Files (Changed, "cde");

      declare
         Prefix : System.Storage_Elements.Storage_Array
           (1 .. Rose.Lists.Schema.Header_Prefix);
      begin
         for I in Prefix'Range loop
            Prefix (I) := System.Storage_Elements.Storage_Element
              (Target.Data (Ada.Streams.Stream_Element_Offset (I)));
         end loop;

         declare
            Length : constant Ada.Streams.Stream_Element_Offset :=
              Ada.Streams.Stream_Element_Offset
                (Rose.Lists.Schema.Header_Length (Prefix));
            Header : constant Ada.Streams.Stream_Element_Array :=
              Target.Data (1 .. Length);
         begin

            --  The last byte of the field table, the high byte of the last
            --  field's kind, changes in Changed's.

            Changed.Data (Length) := Changed.Data (Length) + 1;

            Check (Same.Data (1 .. Length) = Header
                   and then Cuts_Kept
                     (Header, Same.Data (1 .. Same.Last),
                      Same.Data (Length + 1 .. Same.Last)),
                   "append: the same record's list adds only its records");
            Check (Cuts_Kept (Header, Header, (1 .. 0 => 0)),
                   "append: an empty list of the same record adds nothing");
            Check (Cuts_Refused (Header, Other.Data (1 .. Other.Last)),
                   "append: another record's list is refused");
            Check (Cuts_Refused (Header, Changed.Data (1 .. Changed.Last)),
                   "append: another field table is refused");
            Check (Cuts_Refused (Header, Text),
                   "append: bytes that aren't a list are refused");
            Check (Rose.Lists.Appends.Match
                     (Header, Header (1 .. Length - 1))
                   = Rose.Lists.Appends.Partial
                   and then Rose.Lists.Appends.Match
                     (Header, Header (1 .. 3) & 0)
                   = Rose.Lists.Appends.Different,
                   "append: a header cut short is partial until it"
                   & " differs");
         end;
      end;
   end;

   --  Renderers, as petal's text adapter writes a list (ADR 0049;
   --  #1969): the canonical form, the display form and its columns, and
   --  bytes that aren't a list, each written a few bytes at a time, as a
   --  stream's writes come.

   declare
      use System.Storage_Elements;

      LF : constant String := (1 => ASCII.LF);

      First  : constant Files.File_Info :=
        (Name   => To_Unbounded_String ("first"),
         Kind   => Rose.Interfaces.Files.Directory.Directory,
         Size   => 0,
         others => <>);
      Second : constant Files.File_Info :=
        (Name   => To_Unbounded_String ("second"),
         Kind   => Rose.Interfaces.Files.Directory.Ordinary_File,
         Size   => 1234,
         others => <>);

      function List_Bytes return Storage_Array;
      --  First and Second as a list.

      function Rendered
        (Bytes     : Storage_Array;
         Canonical : Boolean;
         Columns   : String := "";
         Defaults  : String := "")
         return String;
      --  The text that a renderer makes of Bytes, given five at a time,
      --  or, if it finds an error, "error: " and the error.

      ----------------
      -- List_Bytes --
      ----------------

      function List_Bytes return Storage_Array is
         Channel : aliased Pipe;
      begin
         declare
            Output : File_Lists.Writer (Channel'Access, 256);
         begin
            Output.Put (First);
            Output.Put (Second);
            Output.Flush;
         end;
         declare
            Result : Storage_Array (1 .. Storage_Offset (Channel.Last));
         begin
            for I in Result'Range loop
               Result (I) :=
                 Storage_Element
                   (Channel.Data (Ada.Streams.Stream_Element_Offset (I)));
            end loop;
            return Result;
         end;
      end List_Bytes;

      --------------
      -- Rendered --
      --------------

      function Rendered
        (Bytes     : Storage_Array;
         Canonical : Boolean;
         Columns   : String := "";
         Defaults  : String := "")
         return String
      is
         Item   : Rose.Lists.Renderers.Renderer;
         Result : Unbounded_String;
         Next   : Storage_Offset := Bytes'First;
      begin
         Item.Start (Canonical, Columns, Defaults);
         while Next <= Bytes'Last loop
            Item.Write
              (Bytes (Next .. Storage_Offset'Min (Next + 4, Bytes'Last)));
            Append (Result, Item.Take_Output);
            Next := Next + 5;
         end loop;
         Item.Finish;
         Append (Result, Item.Take_Output);
         if Item.Error /= "" then
            return "error: " & Item.Error & To_String (Result);
         end if;
         return To_String (Result);
      end Rendered;

      List  : constant Storage_Array := List_Bytes;
      Table : constant String :=
        "name  " & "  " & "kind         " & "  " & "   size"
        & "  " & "created" & "  " & "modified" & LF
        & "first " & "  " & "directory    " & "  " & "    0 B"
        & "  " & "unknown" & "  " & "unknown" & LF
        & "second" & "  " & "ordinary_file" & "  " & "1.2 KiB"
        & "  " & "unknown" & "  " & "unknown" & LF;
      Not_List : constant String := "this is not a list of records";
      Text     : Storage_Array (1 .. Not_List'Length);
   begin
      for I in Text'Range loop
         Text (I) := Character'Pos (Not_List (Positive (I)));
      end loop;

      Check (Rendered (List, True)
             = Files.Image (First) & LF & Files.Image (Second) & LF,
             "render: the canonical form");
      Check (Rendered (List, False) = Table,
             "render: the display form");
      Check (Rendered (List, False, Columns => "Size, name")
             = "   size" & "  " & "name" & LF
             & "    0 B" & "  " & "first" & LF
             & "1.2 KiB" & "  " & "second" & LF,
             "render: chosen columns, in their order");
      Check (Rendered (List, False, Columns => "name,colour")
             = "error: the records have no field 'colour'",
             "render: an unknown column is an error, and no table");
      Check (Rendered (List, False, Defaults => "name,colour,size")
             = "name  " & "  " & "   size" & LF
             & "first " & "  " & "    0 B" & LF
             & "second" & "  " & "1.2 KiB" & LF,
             "render: a default column the records lack is passed over");
      Check (Rendered (List, False, Columns => "size", Defaults => "name")
             = "   size" & LF & "    0 B" & LF & "1.2 KiB" & LF,
             "render: columns over the defaults");
      Check (Rendered (List, True, Columns => "name")
             = Files.Image (First) & LF & Files.Image (Second) & LF,
             "render: the canonical form has every field");
      Check (Rendered (Text, False) = Not_List,
             "render: bytes that aren't a list are text");
   end;

   --  Text as a list of Code_Point (#1724).

   Test_Code_Points.Run (Failures);

   --  A pipe's buffer (#2054).

   Test_Pipe_Buffers.Run (Failures);

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Lists;
