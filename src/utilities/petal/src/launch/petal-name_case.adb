with Ada.Characters.Handling;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Wide_Wide_Characters.Handling;

package body Petal.Name_Case is

   use Ada.Strings.Unbounded;

   function ASCII_Lower (Name : String) return String;
   --  Name with each ASCII capital letter in lower case.

   function Fold (Name : String) return Wide_Wide_String
     with Pre => Is_UTF_8 (Name);
   --  The characters of Name, each in lower case.

   function Is_UTF_8 (Name : String) return Boolean;

   ---------
   -- Add --
   ---------

   procedure Add (Item : in out Suggestions; Name : String) is
   begin
      if Item.Count < Max_Suggestions then
         Item.Count := Item.Count + 1;
         Item.Names (Item.Count) := To_Unbounded_String (Name);
      end if;
   end Add;

   -----------------
   -- ASCII_Lower --
   -----------------

   function ASCII_Lower (Name : String) return String is
      Result : String := Name;
   begin
      for Ch of Result loop
         if Ch in 'A' .. 'Z' then
            Ch := Ada.Characters.Handling.To_Lower (Ch);
         end if;
      end loop;
      return Result;
   end ASCII_Lower;

   ----------
   -- Fold --
   ----------

   function Fold (Name : String) return Wide_Wide_String is
   begin
      return Ada.Wide_Wide_Characters.Handling.To_Lower
        (Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Decode (Name));
   end Fold;

   ----------
   -- Hint --
   ----------

   function Hint (Item : Suggestions) return String is
      Result : Unbounded_String;
   begin
      if Item.Count = 0 then
         return "";
      end if;

      for Index in 1 .. Item.Count loop
         if Index = 1 then
            Append (Result, "; did you mean ");
         elsif Index = Item.Count then
            Append (Result, " or ");
         else
            Append (Result, ", ");
         end if;
         Append (Result, "'" & To_String (Item.Names (Index)) & "'");
      end loop;

      return To_String (Result) & "?";
   end Hint;

   --------------
   -- Is_UTF_8 --
   --------------

   function Is_UTF_8 (Name : String) return Boolean is
   begin
      declare
         Decoded : constant Wide_Wide_String :=
           Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Decode (Name);
         pragma Unreferenced (Decoded);
      begin
         return True;
      end;
   exception
      when Ada.Strings.UTF_Encoding.Encoding_Error =>
         return False;
   end Is_UTF_8;

   ------------------------
   -- Same_Ignoring_Case --
   ------------------------

   function Same_Ignoring_Case (Left, Right : String) return Boolean is
   begin
      if Is_UTF_8 (Left) and then Is_UTF_8 (Right) then
         return Fold (Left) = Fold (Right);
      else
         return ASCII_Lower (Left) = ASCII_Lower (Right);
      end if;
   end Same_Ignoring_Case;

   --------------------------
   -- Starts_Ignoring_Case --
   --------------------------

   function Starts_Ignoring_Case (Name, Prefix : String) return Boolean is
   begin
      if Is_UTF_8 (Name) and then Is_UTF_8 (Prefix) then
         declare
            Folded_Name   : constant Wide_Wide_String := Fold (Name);
            Folded_Prefix : constant Wide_Wide_String := Fold (Prefix);
         begin
            return Folded_Name'Length >= Folded_Prefix'Length
              and then Folded_Name
                         (Folded_Name'First
                          .. Folded_Name'First + Folded_Prefix'Length - 1)
                       = Folded_Prefix;
         end;
      else
         return Name'Length >= Prefix'Length
           and then ASCII_Lower
                      (Name (Name'First .. Name'First + Prefix'Length - 1))
                    = ASCII_Lower (Prefix);
      end if;
   end Starts_Ignoring_Case;

end Petal.Name_Case;
