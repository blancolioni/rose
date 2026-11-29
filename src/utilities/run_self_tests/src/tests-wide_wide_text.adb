with Ada.Containers;
with Ada.Strings.Wide_Wide_Fixed;
with Ada.Strings.Wide_Wide_Hash;
with Ada.Strings.Wide_Wide_Unbounded;
with Ada.Text_IO;
with Ada.Wide_Wide_Characters.Handling;
with Ada.Wide_Wide_Text_IO;

package body Tests.Wide_Wide_Text is

   use Ada.Strings.Wide_Wide_Unbounded;
   use type Ada.Containers.Hash_Type;
   use type Ada.Wide_Wide_Text_IO.Count;

   Lambda         : constant Wide_Wide_Character :=
                      Wide_Wide_Character'Val (16#3BB#);
   Capital_Lambda : constant Wide_Wide_Character :=
                      Wide_Wide_Character'Val (16#39B#);

   Passed : Boolean := True;

   procedure Check
     (Name : String;
      Ok   : Boolean);
   --  Write Name as a failed check, and fail the test, unless Ok.

   -----------
   -- Check --
   -----------

   procedure Check
     (Name : String;
      Ok   : Boolean)
   is
   begin
      if not Ok then
         Ada.Text_IO.Put (": " & Name);
         Passed := False;
      end if;
   end Check;

   -------------------------
   -- Wide_Wide_Text_Test --
   -------------------------

   function Wide_Wide_Text_Test return Boolean is
   begin
      Ada.Text_IO.Put ("Wide_Wide text test");
      Passed := True;

      declare
         use Ada.Wide_Wide_Characters.Handling;
      begin
         Check ("To_Lower (capital lambda)",
                To_Lower (Capital_Lambda) = Lambda);
         Check ("To_Upper (lambda)", To_Upper (Lambda) = Capital_Lambda);
         Check ("Is_Letter (lambda)", Is_Letter (Lambda));
         Check ("Is_Digit (lambda)", not Is_Digit (Lambda));
      end;

      declare
         use Ada.Strings;
         use Ada.Strings.Wide_Wide_Fixed;
         Text : constant Wide_Wide_String :=
                  "  " & Lambda & "x." & Lambda & "  ";
      begin
         Check ("Index", Index (Text, (1 => Lambda)) = 3);
         Check ("Index backward", Index (Text, (1 => Lambda), Backward) = 6);
         Check ("Trim", Trim (Text, Both) = Lambda & "x." & Lambda);
         Check ("Head", Head (Lambda & "x", 4) = Lambda & "x  ");
      end;

      declare
         Item : Unbounded_Wide_Wide_String :=
                  To_Unbounded_Wide_Wide_String ("x");
      begin
         Append (Item, Lambda);
         Append (Item, "y");
         Check ("Length", Length (Item) = 3);
         Check ("Element", Element (Item, 2) = Lambda);
         Check ("Slice", Slice (Item, 2, 3) = Lambda & "y");
         Check ("To_Wide_Wide_String",
                To_Wide_Wide_String (Item) = "x" & Lambda & "y");
         Check ("Hash",
                Ada.Strings.Wide_Wide_Hash (To_Wide_Wide_String (Item))
                = Ada.Strings.Wide_Wide_Hash ("x" & Lambda & "y"));
      end;

      --  Text_IO and Wide_Wide_Text_IO count columns apart, so PASS is two
      --  columns further right on this line than on the others.

      declare
         use Ada.Wide_Wide_Text_IO;
         Start : constant Ada.Wide_Wide_Text_IO.Count := Col (Standard_Output);
      begin
         Put (Standard_Output, " " & Lambda);
         Check ("Col after Put", Col (Standard_Output) = Start + 2);
      end;

      return Passed;
   end Wide_Wide_Text_Test;

end Tests.Wide_Wide_Text;
