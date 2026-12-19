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
   --  - A moment is shown in UTC, as short as the table's Now allows
   --    (#1403): 08:13 on Now's date, 11-29 08:13 on another date in
   --    Now's year, and 2025-11-29 in another year. Without Now, when the
   --    program showing the table has no clock, or one it can't trust, it
   --    is 2026-11-29 08:13.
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

   No_Now : constant Interfaces.Integer_64 := Interfaces.Integer_64'First;
   --  A Now that isn't known: the program showing the table has no clock,
   --  or one that it can't trust.

   function Short_Moment
     (Count : Interfaces.Integer_64;
      Unit  : String;
      Epoch : String;
      Now   : Interfaces.Integer_64 := No_Now)
      return String;
   --  The moment Count of Unit after Epoch, as a cell shows it, in UTC
   --  (#1403). Now is the current time, in nanoseconds since 1970-01-01
   --  00:00:00 UTC. The moment is "HH:MM" on Now's date, "MM-DD HH:MM"
   --  on another date in Now's year, and "YYYY-MM-DD" in another year;
   --  without Now, it is "YYYY-MM-DD HH:MM". A Count of 0, the epoch
   --  itself, is "unknown": a server without a clock records it (ADR
   --  0053, section 4, #1401). Count and Unit, as Moment gives them, if
   --  Unit or Epoch isn't one.

   function Cell
     (Item  : Rose.Lists.Schema.Schema;
      Value : Positive;
      Bytes : Storage_Array;
      Now   : Interfaces.Integer_64 := No_Now)
      return String
     with Pre => Value <= Item.Value_Count;
   --  Value of the record whose encoding is Bytes, as a cell shows it,
   --  but not cut to Max_Width, with Now for its moments (Short_Moment).
   --  "" if the record doesn't have the value, as one from a program
   --  built before the record gained it doesn't.

   function Width (Text : String) return Natural;
   --  The number of characters in Text, which is UTF-8.

   function Cut (Text : String) return String;
   --  Text, or its first Max_Width - 1 characters and "…" if it is wider
   --  than Max_Width.

   type Table is tagged private;
   --  A list's table, built up a record at a time.

   Column_Error : exception;
   --  Start was given a column that the list's records don't have.

   procedure Start
     (Item    : in out Table;
      Header  : Storage_Array;
      Columns : String := "";
      Lenient : Boolean := False);
   --  Begin a table of the list whose header is Header, all of it. Raises
   --  Format_Error if it is malformed. Columns chooses the table's columns
   --  (#1403): "" for every value of the records, in their order, or
   --  names separated by commas, as "name,size,modified", for those
   --  values in that order. A name is a value's dotted path, as the
   --  header row shows it, or the path of a nested record, for each of
   --  its values; case, and spaces around a name, are ignored, and a name
   --  given twice is shown twice. Raises Column_Error, with a message
   --  that says why, if a name is empty or the records have no such
   --  value. With Lenient, as for a record's default columns, which may
   --  name a field that a list written before the record gained it
   --  lacks, such a name, or an empty one, is passed over instead, and
   --  if every name is, the table shows every value.

   function Started (Item : Table) return Boolean;

   procedure Set_Now
     (Item : in out Table;
      Now  : Interfaces.Integer_64);
   --  The current time, in nanoseconds since 1970-01-01 00:00:00 UTC,
   --  for the moments of the rows added after this (Short_Moment). A
   --  table has No_Now until it is set, and Start keeps it.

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
         Values     : Width_Vectors.Vector;
         --  The value that each column shows.
         Rows       : Natural := 0;
         Cells      : Cell_Vectors.Vector;
         --  The header's cells, then each row's, Columns to a row, cut.
         Widths     : Width_Vectors.Vector;
         Numeric    : Flag_Vectors.Vector;
         --  Each column's width, and whether it holds numbers.
         Now        : Interfaces.Integer_64 := No_Now;
         --  The current time, for moments.
      end record;

   function Started (Item : Table) return Boolean
   is (Item.Is_Started);

end Rose.Lists.Display;
