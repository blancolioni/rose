with Ada.Command_Line;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Scheme_Forms;

procedure Test_Scheme_Forms is

   --  Where Scheme_Forms finds the forms in what is typed (#1037): each
   --  check gives a text and the forms in it, separated by " // ", or
   --  "incomplete" if the text ends inside one.

   use Ada.Strings.Unbounded;

   LF : constant String := [ASCII.LF];

   Failures : Natural := 0;
   Checks   : Natural := 0;

   function Forms (Text : String) return String;
   --  The forms in Text, separated by " // ", or "incomplete".

   procedure Check (Text : String; Expected : String);

   -----------
   -- Check --
   -----------

   procedure Check (Text : String; Expected : String) is
      Found : constant String := Forms (Text);
   begin
      Checks := Checks + 1;
      if Found /= Expected then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line
           ("FAIL: [" & Text & "]: expected [" & Expected & "], found ["
            & Found & "]");
      end if;
   end Check;

   -----------
   -- Forms --
   -----------

   function Forms (Text : String) return String is
      Result : Unbounded_String;
      From   : Positive := Text'First;
      First  : Positive;
      Last   : Natural;
      State  : Scheme_Forms.Scan_State;
   begin
      loop
         Scheme_Forms.Next_Form (Text, From, First, Last, State);
         case State is
            when Scheme_Forms.Incomplete =>
               return "incomplete";
            when Scheme_Forms.Complete =>
               exit when Last < First;
               if Length (Result) > 0 then
                  Append (Result, " // ");
               end if;
               Append (Result, Text (First .. Last));
               From := Last + 1;
         end case;
      end loop;
      return To_String (Result);
   end Forms;

begin
   Check ("(+ 1 2)" & LF, "(+ 1 2)");
   Check ("(define (f x)" & LF, "incomplete");
   Check ("(define (f x)" & LF & "  (* x x))" & LF,
          "(define (f x)" & LF & "  (* x x))");
   Check ("(a) (b)" & LF, "(a) // (b)");
   Check ("42 foo #t" & LF, "42 // foo // #t");
   Check ("""a (string""" & LF, """a (string""");
   Check ("""a \"" quote""" & LF, """a \"" quote""");
   Check ("""open" & LF, "incomplete");
   Check ("#\( 1" & LF, "#\( // 1");
   Check ("(string #\space #\))" & LF, "(string #\space #\))");
   Check ("; comment (" & LF & "(x)" & LF, "(x)");
   Check ("#| block ( |# (x)" & LF, "(x)");
   Check ("#| outer #| inner |# still ( |# y" & LF, "y");
   Check ("#| open" & LF, "incomplete");
   Check ("#;(skipped) (kept)" & LF, "(kept)");
   Check ("#;" & LF, "incomplete");
   Check ("'(1 2) `(a ,b ,@c)" & LF, "'(1 2) // `(a ,b ,@c)");
   Check ("'" & LF, "incomplete");
   Check ("' x" & LF, "' x");
   Check ("#(1 2) #u8(3 4)" & LF, "#(1 2) // #u8(3 4)");
   Check ("|odd ( symbol| x" & LF, "|odd ( symbol| // x");
   Check ("[a b]" & LF, "[a b]");
   Check (")" & LF, ")");
   Check (LF & "   " & LF, "");
   Check ("", "");
   Check ("(a ""b)"" #\) c)" & LF, "(a ""b)"" #\) c)");
   Check ("(a (b (c" & LF & "d)) e)" & LF, "(a (b (c" & LF & "d)) e)");
   Check ("x;tail" & LF & "y", "x // y");
   Check ("(λ (x) x)" & LF, "(λ (x) x)");

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Scheme_Forms;
