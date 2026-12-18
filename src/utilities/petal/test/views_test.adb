with Ada.Text_IO;
with Interfaces;

with Petal.Views;

--  Host test of Petal.Views: the default view of one record as another,
--  found in the text of //system/views by the source's name (ADR 0048,
--  section 5; #1343) or by its type id (#1743).

procedure Views_Test is

   use Petal.Views;
   use type Interfaces.Unsigned_64;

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

   --  The table as make-views-table writes it, each line after its
   --  source's type id, with lines that aren't views.

   File_Info_Id : constant Interfaces.Unsigned_64 := 16#714E_68F0_35E0_EF9D#;

   Id_Table : constant String :=
     "16#714E_68F0_35E0_EF9D# view Core.Files.File_Info as"
     & " Core.Dates.Dated Moment => Modified" & LF
     & "16#714E_68F0_35E0_EF9D# view Created of Core.Files.File_Info as"
     & " Core.Dates.Dated Moment => Created" & LF
     & "16#714E_68F0_35E0_EF9D# view Core.Files.File_Info as"
     & " Editor.Location Path => Name" & ASCII.CR & LF
     & "16#20# view Log.Entry_Info as Core.Dates.Dated Moment => Logged"
     & LF
     & "16#20# view Log.Entry_Info as Core.Dates.Dated Moment => Stamp"
     & LF
     & "16#30# view Search.Match as Core.Dates.Dated" & LF
     & LF
     & "garbage" & LF
     & "16#40# vista Odd.Rec as Core.Dates.Dated Moment => X" & LF
     & "16#50# view Short.Rec as" & LF
     & "16#5G# view Bad_Id.Rec as Core.Dates.Dated Moment => X" & LF
     & "16#1_0000_0000_0000_0060# view Long_Id.Rec as Core.Dates.Dated"
     & " Moment => X" & LF
     & "16#70# view Named of Only_Named.Rec as Core.Dates.Dated"
     & " Moment => X" & LF
     & "16#80# Core.Files.File_Info as Core.Dates.Dated Moment => X";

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

   procedure Try_Id
     (Id       : Interfaces.Unsigned_64;
      Bound    : String;
      Expected : Lookup_Result;
      Fields   : String;
      Source   : String;
      Message  : String);
   --  Look up the view of the records whose type id is Id as Bound in
   --  Id_Table, and check that it is Expected, with Fields and Source
   --  when it is found.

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

   ------------
   -- Try_Id --
   ------------

   procedure Try_Id
     (Id       : Interfaces.Unsigned_64;
      Bound    : String;
      Expected : Lookup_Result;
      Fields   : String;
      Source   : String;
      Message  : String)
   is
      Result       : Lookup_Result;
      First        : Positive;
      Last         : Natural;
      Source_First : Positive;
      Source_Last  : Natural;
   begin
      Find_Id (Id_Table, Id, Bound, Result, First, Last,
               Source_First, Source_Last);
      Check (Result = Expected
             and then (Result /= Found
                       or else (Id_Table (First .. Last) = Fields
                                and then Id_Table (Source_First
                                                   .. Source_Last)
                                         = Source)),
             Message);
   end Try_Id;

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

   --  By type id (#1743).

   Try_Id (File_Info_Id, "Core.Dates.Dated", Found, "Moment => Modified",
           "Core.Files.File_Info", "id: the default view, not the named one");
   Try_Id (File_Info_Id, "core.dates.dated", Found, "Moment => Modified",
           "Core.Files.File_Info", "id: the bound without regard to case");
   Try_Id (File_Info_Id, "Editor.Location", Found, "Path => Name",
           "Core.Files.File_Info", "id: a line that ends with CR LF");
   Try_Id (16#30#, "Core.Dates.Dated", Found, "", "Search.Match",
           "id: a view that gives no field");
   Try_Id (16#20#, "Core.Dates.Dated", Ambiguous, "", "",
           "id: two default views");
   Try_Id (16#1234#, "Core.Dates.Dated", No_View, "", "",
           "id: no line has the id");
   Try_Id (File_Info_Id, "Search.Location", No_View, "", "",
           "id: no view as that bound");
   Try_Id (16#70#, "Core.Dates.Dated", No_View, "", "",
           "id: only a named view");
   Try_Id (16#40#, "Core.Dates.Dated", No_View, "", "",
           "id: a line that doesn't say view");
   Try_Id (16#50#, "Core.Dates.Dated", No_View, "", "",
           "id: a line cut short");
   Try_Id (16#60#, "Core.Dates.Dated", No_View, "", "",
           "id: an id too long for 64 bits");
   Try_Id (16#80#, "Core.Dates.Dated", No_View, "", "",
           "id: a line without view");
   Try ("Core.Files.File_Info", "Core.Dates.Dated", Found,
        "Moment => Modified", "by name, in a table with ids",
        Text => Id_Table);
   Try ("Bad_Id.Rec", "Core.Dates.Dated", No_View, "",
        "by name: a line whose id isn't one", Text => Id_Table);

   Check (Is_Id ("16#714E_68F0_35E0_EF9D#") and then Is_Id ("16#0#")
          and then not Is_Id ("16##") and then not Is_Id ("16#_1#")
          and then not Is_Id ("16#1__2#") and then not Is_Id ("8#7#")
          and then not Is_Id ("16#12") and then not Is_Id ("16#1G#")
          and then not Is_Id ("16#1_0000_0000_0000_0000#"),
          "id: what is a type id");
   Check (Id_Value ("16#714E_68F0_35E0_EF9D#") = File_Info_Id
          and then Id_Value ("16#FFFF_FFFF_FFFF_FFFF#")
                     = Interfaces.Unsigned_64'Last,
          "id: its value");

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("views_test: ok");
   else
      Ada.Text_IO.Put_Line ("views_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Views_Test;
