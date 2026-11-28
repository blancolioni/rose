with Ada.Text_IO;

with Petal.Stream_Types;
with Rose.Command_Signatures;

--  Host test of Petal.Stream_Types, and of the records that
--  Rose.Command_Signatures reads from a command's stream lines (#1216).

procedure Stream_Types_Test is

   use Petal.Stream_Types;
   use Rose.Command_Signatures;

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

   Item : Signature;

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

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("stream_types_test: ok");
   else
      Ada.Text_IO.Put_Line ("stream_types_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Stream_Types_Test;
