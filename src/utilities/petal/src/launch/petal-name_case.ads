private with Ada.Strings.Unbounded;

package Petal.Name_Case is

   --  Names that differ only in case, for petal's help in typing them
   --  (#2030). Entry names match exactly (ADR 0042, section 1), so this
   --  is only for completion and for hints when a name isn't found.
   --  Nothing stored depends on it, so the rule can change.
   --
   --  A name is UTF-8, and each of its characters is mapped to lower case
   --  by Ada.Wide_Wide_Characters.Handling. If either name isn't UTF-8,
   --  as when a prefix ends inside a character, the two are compared
   --  byte by byte, ignoring the case of ASCII letters only. This is plain
   --  Ada, so it is tested on the host.

   function Same_Ignoring_Case (Left, Right : String) return Boolean;
   --  Whether Left and Right differ at most in case.

   function Starts_Ignoring_Case (Name, Prefix : String) return Boolean;
   --  Whether Name starts with Prefix, ignoring case.

   Max_Suggestions : constant := 3;

   type Suggestions is private;
   --  The names a hint offers, in the order they were added.

   procedure Add (Item : in out Suggestions; Name : String);
   --  Offer Name too, unless Max_Suggestions are offered already.

   function Hint (Item : Suggestions) return String;
   --  What goes after an error about a missing name: "" if nothing is
   --  offered, or "; did you mean 'A'?", "; did you mean 'A' or 'B'?",
   --  "; did you mean 'A', 'B' or 'C'?".

private

   type Name_Array is
     array (1 .. Max_Suggestions) of Ada.Strings.Unbounded.Unbounded_String;

   type Suggestions is
      record
         Names : Name_Array;
         Count : Natural := 0;
      end record;

end Petal.Name_Case;
