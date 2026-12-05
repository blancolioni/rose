with Ada.Command_Line;
with Ada.Text_IO;

with Interfaces;

with Rose.Configuration_Text;          use Rose.Configuration_Text;

procedure Test_Configuration_Text is

   --  The tests of Rose.Configuration_Text (#732): paths, a leaf's line
   --  ending, and the spellings of Booleans, integers, colours and
   --  choices, good and bad.

   use type Interfaces.Integer_64;
   use type Interfaces.Unsigned_32;

   Failures : Natural := 0;

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   procedure Check
     (Description : String;
      Passed      : Boolean);

   procedure Refuses
     (Description : String;
      Test        : not null access procedure);
   --  Check that Test raises Format_Error.

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if not Passed then
         Ada.Text_IO.Put_Line ("FAIL: " & Description);
         Failures := Failures + 1;
      end if;
   end Check;

   -------------
   -- Refuses --
   -------------

   procedure Refuses
     (Description : String;
      Test        : not null access procedure)
   is
   begin
      Test.all;
      Check (Description & " is refused", False);
   exception
      when Format_Error =>
         null;
   end Refuses;

begin

   --  Paths

   Check ("a is a path", Is_Valid_Path ("a"));
   Check ("a/b/c is a path", Is_Valid_Path ("a/b/c"));
   Check ("background/colour is a path",
          Is_Valid_Path ("background/colour"));
   Check (".petalrc is a path", Is_Valid_Path (".petalrc"));
   Check ("the empty path is refused", not Is_Valid_Path (""));
   Check ("/ is refused", not Is_Valid_Path ("/"));
   Check ("/a is refused", not Is_Valid_Path ("/a"));
   Check ("a/ is refused", not Is_Valid_Path ("a/"));
   Check ("a//b is refused", not Is_Valid_Path ("a//b"));
   Check (". is refused", not Is_Valid_Path ("."));
   Check ("a/./b is refused", not Is_Valid_Path ("a/./b"));
   Check ("a/.. is refused", not Is_Valid_Path ("a/.."));
   Check ("a/...b is a path", Is_Valid_Path ("a/...b"));

   Check ("a has one segment", Segment_Count ("a") = 1);
   Check ("a/bc/d has three segments", Segment_Count ("a/bc/d") = 3);
   Check ("segment 1 of a/bc/d", Segment ("a/bc/d", 1) = "a");
   Check ("segment 2 of a/bc/d", Segment ("a/bc/d", 2) = "bc");
   Check ("segment 3 of a/bc/d", Segment ("a/bc/d", 3) = "d");

   declare
      Path : constant String (5 .. 9) := "xy/zw";
   begin
      Check ("a path that starts at 5", Segment (Path, 2) = "zw");
   end;

   --  Leaves

   Check ("a leaf with a line feed", Leaf_Text ("fill" & LF) = "fill");
   Check ("a leaf with CR LF", Leaf_Text ("fill" & CR & LF) = "fill");
   Check ("a leaf with no line ending", Leaf_Text ("fill") = "fill");
   Check ("an empty leaf", Leaf_Text ("") = "");
   Check ("a leaf of a line feed", Leaf_Text ((1 => LF)) = "");
   Check ("spaces are kept", Leaf_Text (" a b " & LF) = " a b ");
   Check ("a leaf of the longest text",
          Leaf_Text ((1 .. Max_Leaf_Length => 'x') & LF)'Length
            = Max_Leaf_Length);

   declare
      procedure Two_Lines;
      procedure Two_Line_Feeds;
      procedure Inner_CR;
      procedure Too_Long;

      procedure Inner_CR is
         Text : constant String := Leaf_Text ("a" & CR & "b");
      begin
         Check ("a carriage return gave " & Text, False);
      end Inner_CR;

      procedure Too_Long is
         Text : constant String :=
           Leaf_Text ((1 .. Max_Leaf_Length + 1 => 'x'));
      begin
         Check ("a long leaf gave" & Natural'Image (Text'Length), False);
      end Too_Long;

      procedure Two_Line_Feeds is
         Text : constant String := Leaf_Text ("a" & LF & LF);
      begin
         Check ("two line feeds gave " & Text, False);
      end Two_Line_Feeds;

      procedure Two_Lines is
         Text : constant String := Leaf_Text ("a" & LF & "b" & LF);
      begin
         Check ("two lines gave " & Text, False);
      end Two_Lines;

   begin
      Refuses ("a leaf of two lines", Two_Lines'Access);
      Refuses ("a leaf ending in two line feeds", Two_Line_Feeds'Access);
      Refuses ("a carriage return inside a leaf", Inner_CR'Access);
      Refuses ("a leaf that is too long", Too_Long'Access);
   end;

   --  Booleans

   Check ("true", Boolean_Value ("true"));
   Check ("false", not Boolean_Value ("false"));
   Check ("TRUE", Boolean_Value ("TRUE"));
   Check ("False", not Boolean_Value ("False"));

   declare
      procedure Yes;
      procedure One;
      procedure Spaced;
      procedure Empty;

      procedure Empty is
      begin
         Check ("'' gave a Boolean", Boolean_Value (""));
      end Empty;

      procedure One is
      begin
         Check ("1 gave a Boolean", Boolean_Value ("1"));
      end One;

      procedure Spaced is
      begin
         Check ("' true' gave a Boolean", Boolean_Value (" true"));
      end Spaced;

      procedure Yes is
      begin
         Check ("yes gave a Boolean", Boolean_Value ("yes"));
      end Yes;

   begin
      Refuses ("yes as a Boolean", Yes'Access);
      Refuses ("1 as a Boolean", One'Access);
      Refuses ("' true' as a Boolean", Spaced'Access);
      Refuses ("an empty Boolean", Empty'Access);
   end;

   --  Integers

   Check ("0", Integer_Value ("0") = 0);
   Check ("42", Integer_Value ("42") = 42);
   Check ("-17", Integer_Value ("-17") = -17);
   Check ("the largest integer",
          Integer_Value ("9223372036854775807")
            = Interfaces.Integer_64'Last);
   Check ("the smallest integer",
          Integer_Value ("-9223372036854775808")
            = Interfaces.Integer_64'First);

   declare
      procedure Spaced;
      procedure Plus;
      procedure Fraction;
      procedure Hex;
      procedure Too_Large;
      procedure Empty;
      procedure Minus;

      procedure Empty is
      begin
         Check ("'' gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("")), False);
      end Empty;

      procedure Fraction is
      begin
         Check ("1.5 gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("1.5")), False);
      end Fraction;

      procedure Hex is
      begin
         Check ("16#10# gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("16#10#")), False);
      end Hex;

      procedure Minus is
      begin
         Check ("- gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("-")), False);
      end Minus;

      procedure Plus is
      begin
         Check ("+1 gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("+1")), False);
      end Plus;

      procedure Spaced is
      begin
         Check ("' 1' gave" & Interfaces.Integer_64'Image
                  (Integer_Value (" 1")), False);
      end Spaced;

      procedure Too_Large is
      begin
         Check ("2**63 gave" & Interfaces.Integer_64'Image
                  (Integer_Value ("9223372036854775808")), False);
      end Too_Large;

   begin
      Refuses ("an integer with a space", Spaced'Access);
      Refuses ("an integer with a plus", Plus'Access);
      Refuses ("a fraction", Fraction'Access);
      Refuses ("an Ada based number", Hex'Access);
      Refuses ("an integer out of range", Too_Large'Access);
      Refuses ("an empty integer", Empty'Access);
      Refuses ("a minus on its own", Minus'Access);
   end;

   --  Colours

   Check ("#000000", Colour_Value ("#000000") = 0);
   Check ("#ffffff", Colour_Value ("#ffffff") = 16#FF_FFFF#);
   Check ("#FFFFFF", Colour_Value ("#FFFFFF") = 16#FF_FFFF#);
   Check ("#12aB3c", Colour_Value ("#12aB3c") = 16#12_AB_3C#);
   Check ("red is in the high byte", Colour_Value ("#ff0000") = 16#FF_0000#);

   declare
      procedure No_Hash;
      procedure Short;
      procedure Long;
      procedure Bad_Digit;

      procedure Bad_Digit is
      begin
         Check ("#gg0000 gave a colour", Colour_Value ("#gg0000") = 0);
      end Bad_Digit;

      procedure Long is
      begin
         Check ("#ffffff00 gave a colour", Colour_Value ("#ffffff00") = 0);
      end Long;

      procedure No_Hash is
      begin
         Check ("ffffff gave a colour", Colour_Value ("ffffff") = 0);
      end No_Hash;

      procedure Short is
      begin
         Check ("#fff gave a colour", Colour_Value ("#fff") = 0);
      end Short;

   begin
      Refuses ("a colour with no #", No_Hash'Access);
      Refuses ("a short colour", Short'Access);
      Refuses ("a long colour", Long'Access);
      Refuses ("a colour with a bad digit", Bad_Digit'Access);
   end;

   --  Choices

   Check ("centre", Choice_Value ("centre", "centre tile fill") = 1);
   Check ("tile", Choice_Value ("tile", "centre tile fill") = 2);
   Check ("fill", Choice_Value ("fill", "centre tile fill") = 3);
   Check ("Fill", Choice_Value ("Fill", "centre tile fill") = 3);
   Check ("one choice", Choice_Value ("only", "only") = 1);

   declare
      procedure Other;
      procedure Part;
      procedure Two;

      procedure Other is
      begin
         Check ("stretch gave a choice",
                Choice_Value ("stretch", "centre tile fill") = 1);
      end Other;

      procedure Part is
      begin
         Check ("til gave a choice",
                Choice_Value ("til", "centre tile fill") = 1);
      end Part;

      procedure Two is
      begin
         Check ("'tile fill' gave a choice",
                Choice_Value ("tile fill", "centre tile fill") = 1);
      end Two;

   begin
      Refuses ("a word that isn't a choice", Other'Access);
      Refuses ("part of a choice", Part'Access);
      Refuses ("two choices", Two'Access);
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("PASS");
   else
      Ada.Text_IO.Put_Line (Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Configuration_Text;
