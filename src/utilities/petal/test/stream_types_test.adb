with Ada.Text_IO;
with Interfaces;

with Petal.Stream_Types;
with Rose.Command_Signatures;

--  Host test of Petal.Stream_Types, and of the records that
--  Rose.Command_Signatures reads from a command's stream lines (#1216).

procedure Stream_Types_Test is

   use Petal.Stream_Types;
   use Rose.Command_Signatures;
   use type Interfaces.Unsigned_64;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Message : String);

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Message);
      end if;
   end Check;

   LF : constant Character := ASCII.LF;

   Metadata : constant String :=
     "rose-command 1" & LF
     & "name sift" & LF
     & "stream input 0 Core.Files.File_Info 16#0123_4567_89AB_CDEF#" & LF
     & "stream output 1 Core.Units.Sample 16#0000_0000_0000_0001#" & LF
     & "stream error 2" & LF;

   Generic_Metadata : constant String :=
     "rose-command 1" & LF
     & "name since" & LF
     & "parameter T Core.Units.Dated" & LF
     & "argument Key" & LF
     & "type String" & LF
     & "field T" & LF
     & "place item 1" & LF
     & "argument Input" & LF
     & "type interface Streams.Reader" & LF
     & "carries T" & LF
     & "default Streams.Standard_Input" & LF
     & "place cap 0" & LF
     & "argument Output" & LF
     & "type interface Streams.Writer" & LF
     & "carries Core.Files.File_Info 16#0123_4567_89AB_CDEF#" & LF
     & "default Streams.Standard_Output" & LF
     & "place cap 1" & LF
     & "argument T_View" & LF
     & "type String" & LF
     & "view T" & LF
     & "place item 2" & LF;

   --  A Reader without a default, as copy's Source (#1385): it names a
   --  file, and must be given.

   Reader_Metadata : constant String :=
     "rose-command 1" & LF
     & "name copy" & LF
     & "argument Source" & LF
     & "type interface Streams.Reader" & LF
     & "place cap 0" & LF
     & "argument Target" & LF
     & "type interface Files.Transactional_Writable_File" & LF
     & "transactional true" & LF
     & "place cap 1" & LF;

   --  A generic command whose output carries its type parameter, as
   --  since's does, and one that renders records as text, as render does
   --  (#1317).

   T_Output_Metadata : constant String :=
     "rose-command 1" & LF
     & "name since" & LF
     & "parameter T Core.Dates.Dated" & LF
     & "argument Input" & LF
     & "type interface Streams.Reader" & LF
     & "carries T" & LF
     & "default Streams.Standard_Input" & LF
     & "place cap 0" & LF
     & "argument Output" & LF
     & "type interface Streams.Writer" & LF
     & "carries T" & LF
     & "default Streams.Standard_Output" & LF
     & "place cap 1" & LF;

   Render_Metadata : constant String :=
     "rose-command 1" & LF
     & "name render" & LF
     & "stream input 0 Core.Files.File_Info 16#0123_4567_89AB_CDEF#" & LF
     & "stream output 1" & LF
     & "stream error 2" & LF;

   --  Text named as a stream of Code_Point (ADR 0013, section 3; #1724),
   --  by a stream line and by a carries line (idle#177).

   Code_Point_Metadata : constant String :=
     "rose-command 1" & LF
     & "name echo" & LF
     & "stream input 0 Code_Point" & LF
     & "stream output 1 Code_Point" & LF
     & "stream error 2" & LF;

   Code_Point_Argument_Metadata : constant String :=
     "rose-command 1" & LF
     & "name upper" & LF
     & "argument Input" & LF
     & "type interface Streams.Reader" & LF
     & "carries Code_Point" & LF
     & "default Streams.Standard_Input" & LF
     & "place cap 0" & LF
     & "argument Output" & LF
     & "type interface Streams.Writer" & LF
     & "carries Code_Point" & LF
     & "default Streams.Standard_Output" & LF
     & "place cap 1" & LF;

   Item : Signature;

   Of_T  : Boolean;
   Known : Boolean;
   Id    : Interfaces.Unsigned_64;

begin
   Check (Connect ("", "") = Direct, "text to text");
   Check (Connect ("Core.Files.File_Info", "Core.Files.File_Info") = Direct,
          "a record to the same record");
   Check (Connect ("Core.Files.File_Info", "") = Text_Adapter,
          "records to text need the text adapter");
   Check (Connect ("", "Core.Files.File_Info") = Refused,
          "text to records is refused");
   Check (Connect ("Core.Files.File_Info", "Search.Location") = View_Mapping,
          "one record to another needs a view");

   --  Code_Point is text (#1724).

   Check (Connect ("Code_Point", "Code_Point") = Direct,
          "Code_Point to Code_Point");
   Check (Connect ("Code_Point", "") = Direct
          and then Connect ("", "Code_Point") = Direct,
          "Code_Point is the same as text");
   Check (Connect ("Core.Files.File_Info", "Code_Point") = Text_Adapter,
          "records to Code_Point need the text adapter");
   Check (Connect ("Code_Point", "Core.Files.File_Info") = Refused,
          "Code_Point to records is refused");

   Parse (Metadata, Item);
   Check (Item.Valid, "the metadata parses");
   Check (Item.Stream_Count = 3, "three streams");
   Check (Item.Streams (1).Kind = Input_Stream
          and then Item.Streams (1).Cap_Index = 0
          and then Is_Typed (Item.Streams (1))
          and then Value (Item, Item.Streams (1).Record_Name)
                     = "Core.Files.File_Info",
          "standard input carries File_Info, at cap 0");
   Check (Item.Streams (2).Kind = Output_Stream
          and then Item.Streams (2).Cap_Index = 1
          and then Value (Item, Item.Streams (2).Record_Name)
                     = "Core.Units.Sample",
          "standard output carries Sample, at cap 1");
   Check (Item.Streams (3).Kind = Error_Stream
          and then Item.Streams (3).Cap_Index = 2
          and then not Is_Typed (Item.Streams (3)),
          "standard error is text, at cap 2");

   --  A command generic over its records (idle#142, #1226).

   Parse (Generic_Metadata, Item);
   Check (Item.Valid and then Item.Argument_Count = 4,
          "the generic metadata parses");
   Check (Is_Generic (Item) and then Is_Bounded (Item)
          and then Value (Item, Item.Type_Parameter) = "T"
          and then Value (Item, Item.Bound) = "Core.Units.Dated",
          "the type parameter and its bound");
   Check (Value (Item, Item.Arguments (1).Field_Of) = "T"
          and then not Carries_Records (Item.Arguments (1)),
          "a field of T");
   Check (Is_Input_Stream (Item, Item.Arguments (2))
          and then Carries_Records (Item.Arguments (2))
          and then Carried (Item, Item.Arguments (2)) = "T",
          "an input that carries T");
   Check (Defaults_To_Standard_Input (Item, Item.Arguments (2)),
          "an input that defaults to standard input");
   Check (Is_Output_Stream (Item, Item.Arguments (3))
          and then not Is_Input_Stream (Item, Item.Arguments (3))
          and then Carried (Item, Item.Arguments (3))
                     = "Core.Files.File_Info",
          "an output that carries a record, without its type id");
   Check (Item.Arguments (4).Is_View
          and then not Item.Arguments (1).Is_View,
          "the view argument");

   Parse (Reader_Metadata, Item);
   Check (Item.Valid and then Item.Argument_Count = 2,
          "the reader metadata parses");
   Check (Is_Input_Stream (Item, Item.Arguments (1))
          and then not Defaults_To_Standard_Input
                         (Item, Item.Arguments (1)),
          "a reader without a default");
   Check (not Is_Input_Stream (Item, Item.Arguments (2)),
          "a version is not an input");

   --  What ">" makes for a command's output (#1317).

   Parse (Generic_Metadata, Item);
   Check (Writes_Records (Item),
          "an output that carries a record writes records");
   Parse (T_Output_Metadata, Item);
   Check (Item.Valid and then Writes_Records (Item),
          "an output that carries T writes records");
   Parse (Render_Metadata, Item);
   Check (Item.Valid and then not Writes_Records (Item),
          "render writes text");
   Parse (Reader_Metadata, Item);
   Check (not Writes_Records (Item), "copy writes no records");
   Parse (Metadata, Item);
   Check (Writes_Records (Item),
          "a standard output that carries a record writes records");

   --  The type id of what a command writes, for ">>" (#1755).

   Parse (Metadata, Item);
   Output_Type (Item, Of_T, Known, Id);
   Check (Known and then not Of_T and then Id = 1,
          "a typed standard output gives its record's id");
   Parse (Generic_Metadata, Item);
   Output_Type (Item, Of_T, Known, Id);
   Check (Known and then not Of_T and then Id = 16#0123_4567_89AB_CDEF#,
          "an output argument gives its record's id");
   Parse (T_Output_Metadata, Item);
   Output_Type (Item, Of_T, Known, Id);
   Check (Of_T and then not Known and then Id = 0,
          "an output of T has no id in the metadata");
   Parse (Render_Metadata, Item);
   Output_Type (Item, Of_T, Known, Id);
   Check (not Of_T and then not Known, "render's output has no id");

   --  A stream of Code_Point is text (#1724).

   Parse (Code_Point_Metadata, Item);
   Check (Item.Valid and then Item.Stream_Count = 3,
          "the Code_Point metadata parses");
   Check (Item.Streams (1).Kind = Input_Stream
          and then Item.Streams (1).Cap_Index = 0
          and then not Is_Typed (Item.Streams (1))
          and then Item.Streams (1).Code_Points,
          "standard input of Code_Point is text, at cap 0");
   Check (Item.Streams (2).Kind = Output_Stream
          and then Item.Streams (2).Cap_Index = 1
          and then not Is_Typed (Item.Streams (2))
          and then Value (Item, Item.Streams (2).Record_Name) = ""
          and then Item.Streams (2).Code_Points,
          "standard output of Code_Point is text, at cap 1");
   Check (not Is_Typed (Item.Streams (3))
          and then not Item.Streams (3).Code_Points,
          "standard error names no element");
   Check (not Writes_Records (Item), "Code_Point output writes text");
   Output_Type (Item, Of_T, Known, Id);
   Check (not Of_T and then not Known and then Id = 0,
          "Code_Point output has no type id");

   Parse (Code_Point_Argument_Metadata, Item);
   Check (Item.Valid and then Item.Argument_Count = 2,
          "the Code_Point argument metadata parses");
   Check (Is_Input_Stream (Item, Item.Arguments (1))
          and then not Carries_Records (Item.Arguments (1))
          and then Item.Arguments (1).Carries_Code_Points,
          "an input that carries Code_Point is text");
   Check (Is_Output_Stream (Item, Item.Arguments (2))
          and then not Carries_Records (Item.Arguments (2))
          and then Item.Arguments (2).Carries_Code_Points,
          "an output that carries Code_Point is text");
   Check (not Writes_Records (Item),
          "an output that carries Code_Point writes text");
   Output_Type (Item, Of_T, Known, Id);
   Check (not Of_T and then not Known,
          "an output that carries Code_Point has no type id");

   --  A record stream after a Code_Point one isn't text.

   Parse (Metadata, Item);
   Check (Is_Typed (Item.Streams (2))
          and then not Item.Streams (2).Code_Points,
          "a later parse clears Code_Points");

   --  A command that isn't generic, parsed into the same Signature.

   Parse (Metadata, Item);
   Check (not Is_Generic (Item) and then not Is_Bounded (Item),
          "a later parse clears the type parameter");

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("stream_types_test: ok");
   else
      Ada.Text_IO.Put_Line ("stream_types_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Stream_Types_Test;
