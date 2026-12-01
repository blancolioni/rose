with Interfaces;
with System.Storage_Elements;

with Rose.Lists.Schema;

private with Ada.Containers.Indefinite_Vectors;
private with Ada.Containers.Vectors;

package Rose.Lists.Display is

   --  The display form of a list (ADR 0049, section 6), which the console
   --  shows: a table, with a header row of the records' value names, then
   --  a row for each record, its values in columns. It is computed from
   --  the list's field table alone, and is lossy: it is never read back.
   --
   --  - Strings are shown without quotes, and a control character in one
   --    as a space. One longer than Max_Width characters is cut to
   --    Max_Width, its last one "…".
   --  - Enumeration literals are shown as the table writes them, and
   --    Booleans as true and false.
   --  - A number with a unit is scaled to three significant figures, with
   --    its prefix and symbol: 4.0 KiB, 15 KiB, 1.5 s, 250 ms.
   --  - A moment is shown as a UTC date and time: 2026-11-29 08:13:20.
   --  - Numbers are right-aligned, and everything else left-aligned.
   --
   --  Widths count characters, not bytes, since a string is UTF-8.

   use System.Storage_Elements;

   Max_Width : constant := 40;
   --  The most characters a cell shows.

   Separator : constant String := "  ";
   --  Between columns.

   function Scaled
     (Count    : Interfaces.Unsigned_64;
      Unit     : String;
      Prefixes : Prefix_Kind)
      return String;
   --  Count of Unit, scaled to three significant figures with Prefixes.
   --  A decimal Unit's own SI prefix is taken into account, so that 1500
   --  of "ms" is "1.5 s". A count less than the first prefix's step is
   --  shown whole, as is any count with No_Prefixes. Count alone, in
   --  decimal, if Unit is "".

   function Moment
     (Count : Interfaces.Integer_64;
      Unit  : String;
      Epoch : String)
      return String;
   --  The moment Count of Unit after Epoch, as "YYYY-MM-DD HH:MM:SS" in
   --  UTC. Unit is seconds with an SI prefix, such as "ns", and Epoch is
   --  ISO 8601 UTC, as "1970-01-01T00:00:00Z". If either isn't, it is
   --  Count and Unit, as a number with no prefixes.

   function Cell
     (Item  : Rose.Lists.Schema.Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return String
     with Pre => Value <= Item.Value_Count;
   --  Value of the record whose encoding is Bytes, as a cell shows it,
   --  but not cut to Max_Width. "" if the record doesn't have the value,
   --  as one from a program built before the record gained it doesn't.

   function Width (Text : String) return Natural;
   --  The number of characters in Text, which is UTF-8.

   function Cut (Text : String) return String;
   --  Text, or its first Max_Width - 1 characters and "…" if it is wider
   --  than Max_Width.

   type Table is tagged private;
   --  A list's table, built up a record at a time.

   procedure Start
     (Item   : in out Table;
      Header : Storage_Array);
   --  Begin a table of the list whose header is Header, all of it. Raises
   --  Format_Error if it is malformed.

   function Started (Item : Table) return Boolean;

   procedure Add
     (Item  : in out Table;
      Bytes : Storage_Array)
     with Pre => Item.Started;
   --  Add a row for the record whose encoding is Bytes.

   function Line_Count (Item : Table) return Natural;
   --  The header row and a line for each record, or none if the table
   --  wasn't started.

   function Line
     (Item  : Table;
      Index : Positive)
      return String
     with Pre => Index <= Item.Line_Count;
   --  Line Index, the header being 1, padded to the columns' widths, with
   --  no spaces at its end. It has no line feed.

private

   package Cell_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   package Width_Vectors is
     new Ada.Containers.Vectors (Positive, Natural);

   package Flag_Vectors is
     new Ada.Containers.Vectors (Positive, Boolean);

   type Table is tagged
      record
         Is_Started : Boolean := False;
         Schema     : Rose.Lists.Schema.Schema;
         Columns    : Natural := 0;
         Rows       : Natural := 0;
         Cells      : Cell_Vectors.Vector;
         --  The header's cells, then each row's, Columns to a row, cut.
         Widths     : Width_Vectors.Vector;
         Numeric    : Flag_Vectors.Vector;
         --  Each column's width, and whether it holds numbers.
      end record;

   function Started (Item : Table) return Boolean
   is (Item.Is_Started);

end Rose.Lists.Display;
