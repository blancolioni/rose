--  The tests of trellis's boundary with its scripts (ADR 0065, step 3):
--  the library modules Trellis.Host and Trellis, and the binding that
--  leander_binding generates from Trellis.Host. A script is given to
--  Leander as text, as trellis will give it each leaf of its settings,
--  and its exports are found and called through the binding.
--
--     test_trellis_host SHARE
--
--  SHARE is the directory of Leander's library with its images, which the
--  build makes in build/leander-images: "make test-trellis-host" at the
--  top builds and runs this test.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander;
with Leander.Calls;
with Leander.Resources;

with Trellis_Host_Binding;

procedure Test_Trellis_Host is

   package Binding renames Trellis_Host_Binding;

   use Ada.Strings.Unbounded;

   LF : constant Character := ASCII.LF;

   Script : constant String :=
     "module Layouts.Test where" & LF
     & LF
     & "import Trellis" & LF
     & "import qualified Trellis.Host as Host" & LF
     & LF
     & "columns :: Layout" & LF
     & "columns env x y w h n =" & LF
     & "  [ (i, x + gap + (i - 1) * cw, y, cw - gap, h) | i <- [1 .. n] ]"
     & LF
     & "  where" & LF
     & "    gap = parameter env ""gap"" 0" & LF
     & "    cw  = w `div` max 1 n" & LF
     & LF
     & "hostColumns :: Host.Layout" & LF
     & "hostColumns = layout columns" & LF
     & LF
     & "hostRows :: Host.Layout" & LF
     & "hostRows = layout (mirror columns)" & LF
     & LF
     & "onKey :: Env -> Int -> Int -> [Action]" & LF
     & "onKey env key _ = case key of" & LF
     & "  1 -> [ FocusNext, FocusPrevious, FocusMaster, SwapNext" & LF
     & "       , SwapPrevious, SwapMaster, View 3, ShiftTo 4, NextLayout"
     & LF
     & "       , SetLayout ""rows"", SetParameter ""gap"" 5" & LF
     & "       , Adjust ""ratio"" (negate 5), Close, NewTerminal, Reload"
     & LF
     & "       , Pass ]" & LF
     & "  2 -> [ View (workspace env * 100 + windowCount env * 10" & LF
     & "               + focusedWindow env)" & LF
     & "       , SetLayout (layoutName env)" & LF
     & "       , SetParameter ""ratio"" (parameter env ""ratio"" 50) ]"
     & LF
     & "  _ -> []" & LF
     & LF
     & "hostKeys :: Host.OnKey" & LF
     & "hostKeys = keys onKey" & LF
     & LF
     & "statusText :: [Int] -> Env -> String" & LF
     & "statusText counts env =" & LF
     & "  unwords [ show (workspace env), layoutName env" & LF
     & "          , show (windowCount env), show (focusedWindow env)" & LF
     & "          , show (sum counts) ]" & LF
     & LF
     & "hostStatus :: Host.Status" & LF
     & "hostStatus = status statusText" & LF
     & LF
     & "wrong :: Int -> Int" & LF
     & "wrong n = n + 1" & LF
     & LF
     & "foreign export skit ""columns"" hostColumns :: Host.Layout" & LF
     & "foreign export skit ""rows"" hostRows :: Host.Layout" & LF
     & "foreign export skit ""onKey"" hostKeys :: Host.OnKey" & LF
     & "foreign export skit ""statusText"" hostStatus :: Host.Status" & LF
     & "foreign export skit ""wrong"" wrong :: Int -> Int" & LF;

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check
     (Condition   : Boolean;
      Description : String);

   function Image (Places : Binding.Place_Array) return String;
   function Image (Actions : Binding.Action_Array) return String;

   function Has_Name
     (Names : Binding.Name_Array;
      Name  : String)
      return Boolean;

   No_Parameters : constant Binding.Parameters (1 .. 0) :=
                     [others => <>];

   -----------
   -- Check --
   -----------

   procedure Check
     (Condition   : Boolean;
      Description : String)
   is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Description);
      end if;
   end Check;

   --------------
   -- Has_Name --
   --------------

   function Has_Name
     (Names : Binding.Name_Array;
      Name  : String)
      return Boolean
   is
   begin
      return (for some N of Names => To_String (N) = Name);
   end Has_Name;

   -----------
   -- Image --
   -----------

   function Image (Places : Binding.Place_Array) return String is
      Result : Unbounded_String;
   begin
      for P of Places loop
         Append (Result,
                 "(" & P.F1'Image & P.F2'Image & P.F3'Image
                 & P.F4'Image & P.F5'Image & " )");
      end loop;
      return To_String (Result);
   end Image;

   -----------
   -- Image --
   -----------

   function Image (Actions : Binding.Action_Array) return String is
      Result : Unbounded_String;
   begin
      for A of Actions loop
         Append (Result,
                 "(" & A.F1'Image & " """ & To_String (A.F2) & """"
                 & A.F3'Image & " )");
      end loop;
      return To_String (Result);
   end Image;

begin
   if Ada.Command_Line.Argument_Count /= 1 then
      Ada.Text_IO.Put_Line ("usage: test_trellis_host SHARE");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   Leander.Resources.Set_Resource_Path
     (Ada.Command_Line.Argument (1) & "/");

   declare
      H      : Leander.Handle := Leander.Create (1024 * 1024);
      Module : constant String :=
                 H.Supply (Script, Origin => "scripts/layouts/test");
   begin
      Check (Module = "Layouts.Test", "supplied module is " & Module);

      declare
         Diagnostics : constant Leander.Diagnostic_Array :=
                         H.Load_Supplied (Module);
      begin
         for D of Diagnostics loop
            Ada.Text_IO.Put_Line (Leander.Image (D));
         end loop;
         Check (not Leander.Has_Errors (Diagnostics), "script loads");
         if Leander.Has_Errors (Diagnostics) then
            raise Program_Error with "the script doesn't load";
         end if;
      end;

      --  Layouts

      declare
         Names : constant Binding.Name_Array := Binding.Layout_Names (H);
      begin
         Check (Names'Length = 2
                and then Has_Name (Names, "columns")
                and then Has_Name (Names, "rows"),
                "the layouts are columns and rows");
      end;

      declare
         Columns : constant Binding.Layout :=
                     Binding.Find_Layout (H, "columns");
         Rows    : constant Binding.Layout :=
                     Binding.Find_Layout (H, "rows");
         Gap     : constant Binding.Parameters :=
                     [1 => (To_Unbounded_String ("gap"), 2)];
         Placed  : constant String :=
                     Image (Binding.Call (H, Columns, Gap, 1,
                                          0, 0, 100, 50, 2));
         Mirror  : constant String :=
                     Image (Binding.Call (H, Rows, No_Parameters, 1,
                                          0, 0, 100, 50, 2));
      begin
         Check (Placed = "( 1 2 0 48 50 )( 2 52 0 48 50 )",
                "columns with a gap of 2: " & Placed);
         Check (Mirror = "( 1 0 0 100 25 )( 2 0 25 100 25 )",
                "rows, the mirror of columns, gap by default: " & Mirror);
         Check (Image (Binding.Call (H, Columns, No_Parameters, 0,
                                     0, 0, 100, 50, 0)) = "",
                "no windows, no places");
      end;

      --  Keys

      declare
         Keys     : constant Binding.OnKey :=
                      Binding.Find_OnKey (H, "onKey");
         Ratio    : constant Binding.Parameters :=
                      [1 => (To_Unbounded_String ("ratio"), 60)];
         Every    : constant Binding.Action_Array :=
                      Binding.Call (H, Keys, No_Parameters, 1, "tall",
                                    2, 1, 1, 0);
         Expected : constant String :=
                      "( 1 """" 0 )( 2 """" 0 )( 3 """" 0 )( 4 """" 0 )"
                      & "( 5 """" 0 )( 6 """" 0 )( 7 """" 3 )"
                      & "( 8 """" 4 )( 9 """" 0 )( 10 ""rows"" 0 )"
                      & "( 11 ""gap"" 5 )( 12 ""ratio""-5 )"
                      & "( 13 """" 0 )( 14 """" 0 )( 15 """" 0 )"
                      & "( 16 """" 0 )";
         Told     : constant String :=
                      Image (Binding.Call (H, Keys, Ratio, 3, "tall",
                                           4, 2, 2, 0));
      begin
         Check (Image (Every) = Expected,
                "every action's code, name and number: " & Image (Every));
         Check (Told = "( 7 """" 342 )( 10 ""tall"" 0 )( 11 ""ratio"" 60 )",
                "a key binding is told the state: " & Told);
         Check (Binding.Call (H, Keys, Ratio, 3, "tall", 4, 2, 99, 0)'Length
                = 0,
                "an unbound key, no actions");
      end;

      --  Status

      declare
         Status : constant Binding.Status :=
                    Binding.Find_Status (H, "statusText");
         Text   : constant String :=
                    Binding.Call (H, Status, [1, 2, 3], 2, "tall", 1);
         Beyond : constant String :=
                    Binding.Call (H, Status, [1, 2, 3], 7, "wide", 0);
      begin
         Check (Text = "2 tall 2 1 6", "status text: " & Text);
         Check (Beyond = "7 wide 0 0 6",
                "status of a workspace with no count: " & Beyond);
      end;

      --  Exports of the wrong type, or none

      declare
         procedure Refused
           (Kind : String;
            Name : String);

         procedure Refused
           (Kind : String;
            Name : String)
         is
         begin
            if Kind = "Layout" then
               declare
                  Found : constant Binding.Layout :=
                            Binding.Find_Layout (H, Name);
                  pragma Unreferenced (Found);
               begin
                  null;
               end;
            else
               declare
                  Found : constant Binding.Status :=
                            Binding.Find_Status (H, Name);
                  pragma Unreferenced (Found);
               begin
                  null;
               end;
            end if;
            Check (False, Kind & " " & Name & " is refused");
         exception
            when Leander.Calls.Export_Error =>
               Check (True, Kind & " " & Name & " is refused");
         end Refused;

      begin
         Refused ("Layout", "wrong");
         Refused ("Layout", "missing");
         Refused ("Status", "onKey");
      end;

      H.Close;
   end;

   Ada.Text_IO.Put_Line
     ("trellis host test:" & Checks'Image & " checks,"
      & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;

exception
   when E : others =>
      Ada.Text_IO.Put_Line
        ("trellis host test: " & Ada.Exceptions.Exception_Information (E));
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end Test_Trellis_Host;
