with System.Storage_Elements;

with Rose.Packages.Versions;

package body Rose.Packages.Lines is

   use System.Storage_Elements;

   -----------
   -- Field --
   -----------

   function Field
     (Line  : String;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Field_Bounds (Line, Index, First, Last);
      return Line (First .. Last);
   end Field;

   ------------------
   -- Field_Bounds --
   ------------------

   procedure Field_Bounds
     (Line  : String;
      Index : Positive;
      First : out Positive;
      Last  : out Natural)
   is
      Current : Positive := 1;
   begin
      First := Line'First;
      for I in Line'Range loop
         if Line (I) = ' ' then
            if Current = Index then
               Last := I - 1;
               return;
            end if;
            Current := Current + 1;
            First := I + 1;
         end if;
      end loop;

      if Current = Index then
         Last := Line'Last;
      else
         First := Line'First;
         Last := Line'First - 1;
      end if;
   end Field_Bounds;

   -----------------
   -- Field_Count --
   -----------------

   function Field_Count (Line : String) return Positive is
      Count : Positive := 1;
   begin
      for Ch of Line loop
         if Ch = ' ' then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Field_Count;

   -------------
   -- Is_Hash --
   -------------

   function Is_Hash (Text : String) return Boolean is
   begin
      if Text'Length /= 2 * Rose.Crypto.SHA_256.Digest_Length then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' | 'a' .. 'f' then
            return False;
         end if;
      end loop;

      return True;
   end Is_Hash;

   -------------------
   -- Is_Identifier --
   -------------------

   function Is_Identifier (Text : String) return Boolean is
   begin
      if Text'Length = 0
        or else Text (Text'First) not in 'A' .. 'Z' | 'a' .. 'z'
      then
         return False;
      end if;

      for I in Text'First + 1 .. Text'Last loop
         case Text (I) is
            when 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' =>
               null;
            when '_' =>
               if I = Text'Last or else Text (I + 1) = '_' then
                  return False;
               end if;
            when others =>
               return False;
         end case;
      end loop;

      return True;
   end Is_Identifier;

   ---------------------
   -- Is_Package_Name --
   ---------------------

   function Is_Package_Name (Text : String) return Boolean is
      Start : Positive := Text'First;
   begin
      for I in Text'Range loop
         if Text (I) = '.' then
            if not Is_Identifier (Text (Start .. I - 1)) then
               return False;
            end if;
            Start := I + 1;
         end if;
      end loop;

      return Is_Identifier (Text (Start .. Text'Last));
   end Is_Package_Name;

   ---------------
   -- Is_Series --
   ---------------

   function Is_Series (Text : String) return Boolean is
   begin
      for I in Text'Range loop
         if Text (I) = '.' then
            return Versions.Is_Number (Text (Text'First .. I - 1))
              and then Versions.Is_Number (Text (I + 1 .. Text'Last));
         end if;
      end loop;

      return False;
   end Is_Series;

   ---------------
   -- Next_Line --
   ---------------

   procedure Next_Line
     (Text     : String;
      Position : in out Positive;
      First    : out Positive;
      Last     : out Natural)
   is
   begin
      First := Position;
      Last := Text'Last;
      for I in Position .. Text'Last loop
         if Text (I) = Line_Feed then
            Last := I - 1;
            exit;
         end if;
      end loop;
      Position := Last + 2;
   end Next_Line;

   ---------------
   -- To_Digest --
   ---------------

   function To_Digest
     (Hex : String)
      return Rose.Crypto.SHA_256.Digest
   is
      function Value (Ch : Character) return Storage_Element
      is (if Ch in '0' .. '9'
          then Character'Pos (Ch) - Character'Pos ('0')
          else Character'Pos (Ch) - Character'Pos ('a') + 10);

      Result : Rose.Crypto.SHA_256.Digest;
   begin
      for I in Result'Range loop
         declare
            At_Hex : constant Positive :=
              Hex'First + 2 * Natural (I - Result'First);
         begin
            Result (I) := 16 * Value (Hex (At_Hex))
              + Value (Hex (At_Hex + 1));
         end;
      end loop;
      return Result;
   end To_Digest;

end Rose.Packages.Lines;
