with Ada.Command_Line;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Command_Signatures;
with Rose.Launch_Manifests;            use Rose.Launch_Manifests;
with Rose.Launch_Manifests.Bindings;   use Rose.Launch_Manifests.Bindings;

procedure Test_Launch_Manifests is

   --  The tests of Rose.Launch_Manifests (#1324): a launcher's manifest,
   --  and binding one with names in and out of order, missing, unknown,
   --  repeated, of the wrong kind, and wrong.

   Failures : Natural := 0;

   Signature : Rose.Command_Signatures.Signature;
   --  Parsed twice, as petal parses each command it runs into one record.

   procedure Check
     (Description : String;
      Passed      : Boolean);

   function Manifest (Lines : String) return String;
   --  Lines, with each '/' a line feed.

   function Petal return Declarations;
   --  Some of petal's names: three caps, a required cap argument, and
   --  then a Boolean word, a string with a default, and a list.

   function Petal_Bind
     (Text       : String;
      Cap_Count  : Natural;
      Words      : Word_Values := (others => 0);
      Word_Count : Natural := 0;
      Item_Count : Natural := 1)
      return Binding;

   procedure Check_Place
     (Description : String;
      Result      : Binding;
      Index       : Positive;
      Expected    : Sent_Place);

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS " & Description);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Description);
         Failures := Failures + 1;
      end if;
   end Check;

   -----------------
   -- Check_Place --
   -----------------

   procedure Check_Place
     (Description : String;
      Result      : Binding;
      Index       : Positive;
      Expected    : Sent_Place)
   is
   begin
      Check (Description, Result.Places (Index) = Expected);
   end Check_Place;

   --------------
   -- Manifest --
   --------------

   function Manifest (Lines : String) return String is
      Result : String := Lines;
   begin
      for Ch of Result loop
         if Ch = '/' then
            Ch := Character'Val (10);
         end if;
      end loop;
      return Result;
   end Manifest;

   -----------
   -- Petal --
   -----------

   function Petal return Declarations is
      Result : Declarations;
   begin
      Clear (Result);
      Add (Result, Cap_Entry, "Streams.Standard_Input");
      Add (Result, Cap_Entry, "Streams.Standard_Output");
      Add (Result, Cap_Entry, "Screens.Window_Service");
      Add (Result, Cap_Entry, "User", Required => True);
      Add (Result, Word_Entry, "Login");
      Add (Result, String_Entry, "Startup");
      Add (Result, List_Entry, "Arguments");
      return Result;
   end Petal;

   ----------------
   -- Petal_Bind --
   ----------------

   function Petal_Bind
     (Text       : String;
      Cap_Count  : Natural;
      Words      : Word_Values := (others => 0);
      Word_Count : Natural := 0;
      Item_Count : Natural := 1)
      return Binding
   is
      Result : Binding;
   begin
      Bind (Petal, Manifest (Text), Cap_Count, Words, Word_Count,
            Item_Count, Result);
      return Result;
   end Petal_Bind;

   Not_Sent : constant Sent_Place := (Sent => False, others => 0);

begin

   --  A launcher's manifest.

   declare
      Writer_1 : Writer;
   begin
      Clear (Writer_1);
      Add (Writer_1, Cap_Entry, "Streams.Standard_Output");
      Add (Writer_1, Word_Entry, "New_Line");
      Add (Writer_1, List_Entry, "Arguments");
      Check ("writer",
             Text (Writer_1)
             = Manifest ("c Streams.Standard_Output/w New_Line/"
                         & "l Arguments/"));
      Clear (Writer_1);
      Check ("writer cleared", Text (Writer_1) = "");
   end;

   --  The manifest as a buffer item, after another.

   declare
      use System.Storage_Elements;
      Writer_1 : Writer;
      Buffer   : Storage_Array (1 .. 32) := (others => 255);
      Last     : Storage_Offset := 4;
   begin
      Clear (Writer_1);
      Add (Writer_1, Cap_Entry, "Ab");
      Put_Item (Writer_1, Buffer, Last);
      Check ("item length", Last = 16);
      Check ("item",
             Buffer (5 .. 16)
             = (5, 0, 0, 0,
                Character'Pos ('c'), Character'Pos (' '),
                Character'Pos ('A'), Character'Pos ('b'),
                10, 0, 0, 0));
      Check ("item left the rest", Buffer (17) = 255);

      Last := 24;
      Put_Item (Writer_1, Buffer, Last);
      Check ("item that doesn't fit", Last = 24 and then Buffer (25) = 255);
   end;

   --  A manifest that overflows.

   declare
      Writer_1 : Writer;
      Long     : constant String (1 .. 1000) := (others => 'x');
   begin
      Clear (Writer_1);
      for I in 1 .. 4 loop
         Add (Writer_1, Cap_Entry, Long);
      end loop;
      Check ("not overflowed", not Overflowed (Writer_1));
      Add (Writer_1, Cap_Entry, Long);
      Check ("overflowed", Overflowed (Writer_1));
      Check ("overflow left the manifest", Length (Writer_1) = 4 * 1003);
      Clear (Writer_1);
      Check ("clear ends the overflow", not Overflowed (Writer_1));
   end;

   --  Every name, in declaration order.

   declare
      Words  : constant Word_Values := (1, 2, others => 0);
      Result : constant Binding :=
        Petal_Bind
          ("c Streams.Standard_Input/c Streams.Standard_Output/"
           & "c Screens.Window_Service/c User/w Login/s Startup/"
           & "l Arguments/",
           Cap_Count => 4, Words => Words, Word_Count => 2,
           Item_Count => 4);
   begin
      Check ("in order: bound", Result.Status = Bound);
      Check_Place ("in order: first cap", Result, 1,
                   (Sent => True, Index => 0, others => 0));
      Check_Place ("in order: User", Result, 4,
                   (Sent => True, Index => 3, others => 0));
      Check_Place ("in order: word", Result, 5,
                   (Sent => True, Index => 0, others => 0));
      Check_Place ("in order: string", Result, 6,
                   (Sent => True, Index => 2, others => 0));
      Check_Place ("in order: list", Result, 7,
                   (Sent => True, Index => 3, Word => 1, Count => 2));
      Check ("in order: no unknown caps",
             Result.Unknown_Caps = (Cap_Flags'Range => False));
   end;

   --  Out of order, in another case, with the kinds interleaved.

   declare
      Words  : constant Word_Values := (0, 1, others => 0);
      Result : constant Binding :=
        Petal_Bind
          ("l ARGUMENTS/c user/s startup/w login/"
           & "c screens.window_service/c Streams.Standard_Output/"
           & "c Streams.Standard_Input/",
           Cap_Count => 4, Words => Words, Word_Count => 2,
           Item_Count => 2);
   begin
      Check ("out of order: bound", Result.Status = Bound);
      Check_Place ("out of order: User", Result, 4,
                   (Sent => True, Index => 0, others => 0));
      Check_Place ("out of order: input", Result, 1,
                   (Sent => True, Index => 3, others => 0));
      Check_Place ("out of order: empty list", Result, 7,
                   (Sent => True, Index => 2, Word => 0, Count => 0));
      Check_Place ("out of order: string", Result, 6,
                   (Sent => True, Index => 2, others => 0));
      Check_Place ("out of order: word", Result, 5,
                   (Sent => True, Index => 1, others => 0));
   end;

   --  Missing names: a cap and arguments with defaults aren't sent, and
   --  a required argument fails the launch.

   declare
      Result : constant Binding := Petal_Bind ("c User/", Cap_Count => 1);
   begin
      Check ("missing: bound", Result.Status = Bound);
      Check_Place ("missing: cap", Result, 3, Not_Sent);
      Check_Place ("missing: word", Result, 5, Not_Sent);
      Check_Place ("missing: list", Result, 7, Not_Sent);
   end;

   declare
      Result : constant Binding :=
        Petal_Bind ("c Streams.Standard_Input/", Cap_Count => 1);
   begin
      Check ("missing required", Result.Status = Missing_Argument);
      Check ("missing required: message",
             Message (Petal, "", Result) = "missing argument User");
   end;

   --  Unknown names are ignored, and unknown caps are to be deleted.

   declare
      Result : constant Binding :=
        Petal_Bind
          ("c Network.Status_Service/c User/w Verbose/s Startup_Script/"
           & "c Time.Timer_Service/",
           Cap_Count => 3, Word_Count => 1, Item_Count => 2);
   begin
      Check ("unknown: bound", Result.Status = Bound);
      Check_Place ("unknown: User", Result, 4,
                   (Sent => True, Index => 1, others => 0));
      Check ("unknown: caps",
             Result.Unknown_Caps
             = Cap_Flags'(0 | 2 => True, others => False));
      Check_Place ("unknown: string isn't Startup", Result, 6, Not_Sent);
   end;

   --  A repeated name, in any case, fails the launch.

   declare
      Text   : constant String := Manifest ("c User/w Login/c USER/");
      Result : Binding;
   begin
      Bind (Petal, Text, 2, (others => 0), 1, 1, Result);
      Check ("repeated", Result.Status = Repeated_Name);
      Check ("repeated: message",
             Message (Petal, Text, Result) = "USER is given twice");
   end;

   declare
      Result : constant Binding :=
        Petal_Bind ("c User/c Other/c other/", Cap_Count => 3);
   begin
      Check ("repeated unknown", Result.Status = Repeated_Name);
   end;

   --  A declared name sent as another kind.

   declare
      Result : constant Binding :=
        Petal_Bind ("c User/w Startup/", Cap_Count => 1, Word_Count => 1);
   begin
      Check ("wrong kind", Result.Status = Wrong_Kind);
      Check ("wrong kind: message",
             Message (Petal, "", Result)
             = "Startup is given as the wrong kind of value");
   end;

   --  Manifests that aren't right.

   Check ("bad: more caps than sent",
          Petal_Bind ("c User/c Streams.Standard_Input/", Cap_Count => 1)
            .Status = Bad_Manifest);
   declare
      Text   : constant String :=
        Manifest ("c User/c Streams.Standard_Input/");
      Result : Binding;
   begin
      Bind (Petal, Text, 1, (others => 0), 0, 1, Result);
      Check ("bad: message",
             Message (Petal, Text, Result)
             = "the launch call's manifest is wrong at line 2"
               & " (Streams.Standard_Input): more caps than the call sent");
   end;
   Check ("bad: more words than sent",
          Petal_Bind ("c User/w Login/", Cap_Count => 1)
            .Status = Bad_Manifest);
   Check ("bad: more items than sent",
          Petal_Bind ("c User/s Startup/", Cap_Count => 1)
            .Status = Bad_Manifest);
   Check ("bad: list longer than the items",
          Petal_Bind ("c User/l Arguments/", Cap_Count => 1,
                      Words => (5, others => 0), Word_Count => 1,
                      Item_Count => 3)
            .Status = Bad_Manifest);
   Check ("bad: kind letter",
          Petal_Bind ("x User/", Cap_Count => 1).Status = Bad_Manifest);
   declare
      Text   : constant String :=
        Manifest ("c User/x B") & Character'Val (1) & Manifest ("d/");
      Result : Binding;
   begin
      Bind (Petal, Text, 1, (others => 0), 0, 1, Result);
      Check ("bad: line message",
             Message (Petal, Text, Result)
             = "the launch call's manifest is wrong at line 2:"
               & " ""x B?d""");
   end;
   Check ("bad: no space",
          Petal_Bind ("cUser/", Cap_Count => 1).Status = Bad_Manifest);
   Check ("bad: empty name",
          Petal_Bind ("c /", Cap_Count => 1).Status = Bad_Manifest);
   Check ("bad: space in name",
          Petal_Bind ("c Us er/", Cap_Count => 1).Status = Bad_Manifest);
   Check ("last line without a line feed",
          Petal_Bind ("c User", Cap_Count => 1).Status = Bound);
   Check ("empty manifest, required missing",
          Petal_Bind ("", Cap_Count => 0).Status = Missing_Argument);

   --  A signature parsed into a record that held another keeps none of
   --  the other's member names.

   Rose.Command_Signatures.Parse
     ("member Streams.Standard_Output 0" & Character'Val (10)
      & "member Caps.Create_Endpoint 1" & Character'Val (10),
      Signature);
   Rose.Command_Signatures.Parse
     ("member Name 0" & Character'Val (10), Signature);
   Check ("reparsed: member count", Signature.Member_Count = 1);
   Check ("reparsed: cap name",
          Rose.Command_Signatures.Cap_Name (Signature, 0) = "Name");
   Check ("reparsed: old cap gone",
          Rose.Command_Signatures.Cap_Name (Signature, 1) = "");

   --  A library role (ADR 0062): its library line, after its cap line,
   --  names the role with its group and gives the package. A role with no
   --  library line keeps its own kind.

   declare
      use Rose.Command_Signatures;
      LF : constant Character := Character'Val (10);
   begin
      Parse
        ("cap Tests_Library Files.Directory 0" & LF
         & "member Core.Tests_Library 0" & LF
         & "library Core.Tests_Library Rose.Core.Tests" & LF
         & "cap Package_Library Files.Directory 1" & LF
         & "member Files.Package_Library 1" & LF
         & "cap Other_Directory Files.Directory 2" & LF
         & "member Core.Other_Directory 2" & LF,
         Signature);
      Check ("library: role count", Signature.Role_Cap_Count = 3);
      Check ("library: kind",
             Signature.Role_Caps (1).Kind = Library_Role_Cap);
      Check ("library: package",
             Value (Signature, Signature.Role_Caps (1).Library)
             = "Rose.Core.Tests");
      Check ("library: cap index", Signature.Role_Caps (1).Cap_Index = 0);
      Check ("library: own package library",
             Signature.Role_Caps (2).Kind = Package_Library_Cap);
      Check ("library: other role",
             Signature.Role_Caps (3).Kind = Other_Role_Cap);
      Check ("library: other role has no package",
             Value (Signature, Signature.Role_Caps (3).Library) = "");
      Check ("library: no major",
             Value (Signature, Signature.Role_Caps (1).Major) = "");
   end;

   --  A library role with a major (idle's Major aspect; #2078): the
   --  library line's last field is the major, apart from the package.

   declare
      use Rose.Command_Signatures;
      LF : constant Character := Character'Val (10);
   begin
      Parse
        ("cap Test_Library Files.Directory 0" & LF
         & "member Core.Test_Library 0" & LF
         & "library Core.Test_Library Rose.Core.Package_Test 1" & LF
         & "cap Installed_Service Packages.Installed 1" & LF
         & "member Packages.Installed_Service 1" & LF,
         Signature);
      Check ("major: role count", Signature.Role_Cap_Count = 2);
      Check ("major: kind",
             Signature.Role_Caps (1).Kind = Library_Role_Cap);
      Check ("major: package",
             Value (Signature, Signature.Role_Caps (1).Library)
             = "Rose.Core.Package_Test");
      Check ("major: major",
             Value (Signature, Signature.Role_Caps (1).Major) = "1");
      Check ("major: installed service",
             Signature.Role_Caps (2).Kind = Installed_Service_Cap);
   end;

   --  The Named_Directories role has a kind of its own, for which petal
   --  gives its session's names server (#1396). Directory_Names, the
   --  interface it inherits, is not a role.

   declare
      use Rose.Command_Signatures;
      LF : constant Character := Character'Val (10);
   begin
      Parse
        ("cap Named_Directories Files.Directory_Names 0" & LF
         & "member Files.Named_Directories 0" & LF
         & "cap Directory_Names Files.Directory_Names 1" & LF
         & "member Files.Directory_Names 1" & LF,
         Signature);
      Check ("names: role count", Signature.Role_Cap_Count = 2);
      Check ("names: kind",
             Signature.Role_Caps (1).Kind = Named_Directories_Cap);
      Check ("names: cap index", Signature.Role_Caps (1).Cap_Index = 0);
      Check ("names: other role",
             Signature.Role_Caps (2).Kind = Other_Role_Cap);
   end;

   --  An out argument (#1632) is a result, kept apart from the arguments
   --  that a launcher gives: the arguments after it keep their order.

   declare
      use Rose.Command_Signatures;
      LF : constant Character := Character'Val (10);
   begin
      Parse
        ("argument Startup" & LF
         & "type String" & LF
         & "place item 1" & LF
         & "argument Interpreter" & LF
         & "type interface Commands.Interpreter" & LF
         & "mode out" & LF
         & "result cap 1" & LF
         & "argument Count" & LF
         & "type Natural" & LF
         & "mode out" & LF
         & "result word 0" & LF
         & "argument Interactive" & LF
         & "type Boolean" & LF
         & "place word 0" & LF,
         Signature);
      Check ("results: argument count", Signature.Argument_Count = 2);
      Check ("results: first argument",
             Value (Signature, Signature.Arguments (1).Name) = "Startup");
      Check ("results: argument after the result",
             Value (Signature, Signature.Arguments (2).Name)
             = "Interactive");
      Check ("results: count", Signature.Result_Count = 1);
      Check ("results: name",
             Value (Signature, Signature.Results (1).Name) = "Interpreter");
      Check ("results: interface",
             Value (Signature, Signature.Results (1).Interface_Name)
             = "Commands.Interpreter");
      Check ("results: cap", Signature.Results (1).Cap_Index = 1);

      Parse ("argument Startup" & LF & "type String" & LF, Signature);
      Check ("results: reparsed", Signature.Result_Count = 0);
   end;

   if Failures > 0 then
      Ada.Text_IO.Put_Line (Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Launch_Manifests;
