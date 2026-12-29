with System.Storage_Elements;

with Rose.Packages.Lines;

package body Rose.Packages.Index_Checks is

   use type System.Storage_Elements.Storage_Array;
   use type System.Storage_Elements.Storage_Offset;

   Sequence_Keyword : constant String := "sequence ";
   Index_Keyword    : constant String := "index ";
   Hash_Length      : constant := 2 * Rose.Crypto.SHA_256.Digest_Length;

   function Day_Number
     (Year  : Positive;
      Month : Positive;
      Day   : Positive)
      return Natural
     with Pre => Year >= 1970 and then Month in 1 .. 12;
   --  The days from 1970-01-01 to the date

   function Day_Of (Time : String) return Natural
     with Pre => Indexes.Is_Published (Time);
   --  The days from 1970-01-01 to Time's date

   function Field
     (Time  : String;
      First : Positive;
      Count : Positive)
      return Natural;
   --  The number of Count digits of Time, from its First'th character

   function First_Line_End (Text : String) return Natural;
   --  The position of the first line feed in Text, or 0

   function Image
     (Value : Natural;
      Count : Positive)
      return String
     with Post => Image'Result'Length = Count;
   --  Value in decimal, in Count digits, with leading zeros

   function Second_Of (Time : String) return Natural
     with Pre => Indexes.Is_Published (Time);
   --  The seconds from the start of Time's day to Time

   --------------------
   -- Check_Sequence --
   --------------------

   function Check_Sequence
     (Recorded : String;
      Sequence : String;
      Digest   : Rose.Crypto.SHA_256.Digest)
      return Sequence_Check
   is
   begin
      if Recorded = "" then
         return First_Index;
      end if;

      declare
         Recorded_Sequence : constant String := Record_Sequence (Recorded);
      begin
         if Versions.Number_Less (Sequence, Recorded_Sequence) then
            return Older_Index;
         elsif Versions.Number_Less (Recorded_Sequence, Sequence) then
            return Newer_Index;
         elsif Record_Digest (Recorded) = Digest then
            return Same_Index;
         else
            return Changed_Index;
         end if;
      end;
   end Check_Sequence;

   ----------------
   -- Day_Number --
   ----------------

   function Day_Number
     (Year  : Positive;
      Month : Positive;
      Day   : Positive)
      return Natural
   is

      --  Days from civil, counting years from March, so that a leap day
      --  is the last day of its year.

      Shifted_Year : constant Natural :=
        (if Month <= 2 then Year - 1 else Year);
      Era          : constant Natural := Shifted_Year / 400;
      Year_Of_Era  : constant Natural := Shifted_Year - Era * 400;
      From_March   : constant Natural :=
        (if Month > 2 then Month - 3 else Month + 9);
      Day_Of_Year  : constant Natural :=
        (153 * From_March + 2) / 5 + Day - 1;
      Day_Of_Era   : constant Natural :=
        Year_Of_Era * 365 + Year_Of_Era / 4 - Year_Of_Era / 100
        + Day_Of_Year;
   begin
      return Era * 146_097 + Day_Of_Era - 719_468;
   end Day_Number;

   ------------
   -- Day_Of --
   ------------

   function Day_Of (Time : String) return Natural is
   begin
      return Day_Number
        (Year  => Field (Time, 1, 4),
         Month => Field (Time, 6, 2),
         Day   => Field (Time, 9, 2));
   end Day_Of;

   -----------
   -- Field --
   -----------

   function Field
     (Time  : String;
      First : Positive;
      Count : Positive)
      return Natural
   is
      Result : Natural := 0;
   begin
      for I in First .. First + Count - 1 loop
         Result := Result * 10
           + Character'Pos (Time (Time'First + I - 1))
           - Character'Pos ('0');
      end loop;
      return Result;
   end Field;

   --------------------
   -- First_Line_End --
   --------------------

   function First_Line_End (Text : String) return Natural is
   begin
      for I in Text'Range loop
         if Text (I) = Lines.Line_Feed then
            return I;
         end if;
      end loop;
      return 0;
   end First_Line_End;

   -----------
   -- Image --
   -----------

   function Image
     (Value : Natural;
      Count : Positive)
      return String
   is
      Result : String (1 .. Count);
      Rest   : Natural := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Character'Val (Character'Pos ('0') + Rest mod 10);
         Rest := Rest / 10;
      end loop;
      return Result;
   end Image;

   ---------------
   -- Is_Record --
   ---------------

   function Is_Record (Text : String) return Boolean is
      Line_End : constant Natural := First_Line_End (Text);
   begin
      if Line_End = 0
        or else Line_End - Text'First < Sequence_Keyword'Length
        or else Text (Text'First .. Text'First + Sequence_Keyword'Length - 1)
                  /= Sequence_Keyword
        or else not Versions.Is_Number
          (Text (Text'First + Sequence_Keyword'Length .. Line_End - 1))
      then
         return False;
      end if;

      declare
         Rest : constant String := Text (Line_End + 1 .. Text'Last);
      begin
         return Rest'Length = Index_Keyword'Length + Hash_Length + 1
           and then Rest (Rest'First .. Rest'First + Index_Keyword'Length - 1)
                      = Index_Keyword
           and then Lines.Is_Hash
             (Rest (Rest'First + Index_Keyword'Length .. Rest'Last - 1))
           and then Rest (Rest'Last) = Lines.Line_Feed;
      end;
   end Is_Record;

   ----------------
   -- Is_Too_Old --
   ----------------

   function Is_Too_Old
     (Published   : String;
      Now         : String;
      Longest_Age : Positive)
      return Boolean
   is
      Days : constant Integer := Day_Of (Now) - Day_Of (Published);
   begin
      return Days > Longest_Age
        or else (Days = Longest_Age
                 and then Second_Of (Now) > Second_Of (Published));
   end Is_Too_Old;

   -------------------
   -- Record_Digest --
   -------------------

   function Record_Digest
     (Text : String)
      return Rose.Crypto.SHA_256.Digest
   is
      First : constant Positive :=
        First_Line_End (Text) + 1 + Index_Keyword'Length;
   begin
      return Lines.To_Digest (Text (First .. First + Hash_Length - 1));
   end Record_Digest;

   ---------------------
   -- Record_Sequence --
   ---------------------

   function Record_Sequence (Text : String) return String is
   begin
      return Text
        (Text'First + Sequence_Keyword'Length .. First_Line_End (Text) - 1);
   end Record_Sequence;

   -----------------
   -- Record_Text --
   -----------------

   function Record_Text
     (Sequence : String;
      Digest   : Rose.Crypto.SHA_256.Digest)
      return String
   is
      Hex_Digits : constant String := "0123456789abcdef";
      Hex        : String (1 .. Hash_Length);
   begin
      for I in Digest'Range loop
         declare
            Byte     : constant Natural := Natural (Digest (I));
            Position : constant Positive :=
              2 * Natural (I - Digest'First) + 1;
         begin
            Hex (Position) := Hex_Digits (Byte / 16 + 1);
            Hex (Position + 1) := Hex_Digits (Byte mod 16 + 1);
         end;
      end loop;

      return Sequence_Keyword & Sequence & Lines.Line_Feed
        & Index_Keyword & Hex & Lines.Line_Feed;
   end Record_Text;

   ---------------
   -- Second_Of --
   ---------------

   function Second_Of (Time : String) return Natural is
   begin
      return Field (Time, 12, 2) * 3600
        + Field (Time, 15, 2) * 60
        + Field (Time, 18, 2);
   end Second_Of;

   ---------------
   -- Time_Text --
   ---------------

   function Time_Text
     (Year   : Positive;
      Month  : Positive;
      Day    : Positive;
      Hour   : Natural;
      Minute : Natural;
      Second : Natural)
      return String
   is
   begin
      return Image (Year, 4) & "-" & Image (Month, 2) & "-" & Image (Day, 2)
        & "T" & Image (Hour, 2) & ":" & Image (Minute, 2)
        & ":" & Image (Second, 2) & "Z";
   end Time_Text;

end Rose.Packages.Index_Checks;
