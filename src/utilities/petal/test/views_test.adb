with Ada.Text_IO;

with Petal.Views;

--  Host test of Petal.Views: the default view of one record as another,
--  found in the text of //system/views (ADR 0048, section 5; #1343).

procedure Views_Test is

   use Petal.Views;

   Failures : Natural := 0;

   LF : constant Character := ASCII.LF;

   Table : constant String :=
     "view Core.Files.File_Info as Core.Dates.Dated Moment => Modified"
     & LF
     & "view Created of Core.Files.File_Info as Core.Dates.Dated"
     & " Moment => Created" & LF
     & "view Search.Match as Editor.Location Path => Where.File;"
     & " Line => Where.Line" & LF
     & "view Log.Entry_Info as Core.Dates.Dated Moment => Logged" & LF
     & "view Log.Entry_Info as Core.Dates.Dated Moment => Stamp" & LF
     & "view Search.Match as Core.Dates.Dated" & LF;

   procedure Check (Condition : Boolean; Message : String);

   procedure Try
     (Source   : String;
      Bound    : String;
      Expected : Lookup_Result;
      Fields   : String;
      Message  : String;
      Text     : String := Table);
   --  Look up the view of Source as Bound in Text, and check that it is
   --  Expected, with Fields when it is found.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Message);
      end if;
   end Check;

   ---------
   -- Try --
   ---------

   procedure Try
     (Source   : String;
      Bound    : String;
      Expected : Lookup_Result;
      Fields   : String;
      Message  : String;
      Text     : String := Table)
   is
      Result : Lookup_Result;
      First  : Positive;
      Last   : Natural;
   begin
      Find (Text, Source, Bound, Result, First, Last);
      Check (Result = Expected
             and then (Result /= Found or else Text (First .. Last) = Fields),
             Message);
   end Try;

begin
   Try ("Core.Files.File_Info", "Core.Dates.Dated", Found,
        "Moment => Modified", "the default view, not the named one");
   Try ("core.files.file_info", "CORE.DATES.DATED", Found,
        "Moment => Modified", "names without regard to case");
   Try ("Search.Match", "Editor.Location", Found,
        "Path => Where.File; Line => Where.Line", "a view of two fields");
   Try ("Search.Match", "Core.Dates.Dated", Found, "",
        "a view that gives no field");
   Try ("Core.Processes.Process_Info", "Core.Dates.Dated", No_View, "",
        "no view of a record");
   Try ("Core.Files.File_Info", "Editor.Location", No_View, "",
        "no view as that bound");
   Try ("Log.Entry_Info", "Core.Dates.Dated", Ambiguous, "",
        "two default views");
   Try ("Core.Dates.Dated", "Core.Dates.Dated", Found, "",
        "the bound itself needs no view");
   Try ("Core.Files.File_Info", "Core.Dates.Dated", No_View, "",
        "an empty table", Text => "");
   Try ("Core.Files.File_Info", "Core.Dates.Dated", Found,
        "Moment => Modified", "a last line without a line feed",
        Text => "view Core.Files.File_Info as Core.Dates.Dated"
                & " Moment => Modified");
   Try ("Core.Files", "Core.Dates.Dated", No_View, "",
        "a source that is only the start of a name");

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("views_test: ok");
   else
      Ada.Text_IO.Put_Line ("views_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Views_Test;
