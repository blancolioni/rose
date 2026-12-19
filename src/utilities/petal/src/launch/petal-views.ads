with Interfaces;

package Petal.Views is

   --  The views that a command with a bound reads its records through
   --  (ADR 0048, section 5; #1343, #1743). //system/views lists the views
   --  that the interfaces declare, one to a line, as idle --list-views
   --  writes them, each after the type id of its source record, which
   --  scripts/make-views-table takes from interfaces/endpoint-ids.txt:
   --
   --     16#714E_68F0_35E0_EF9D# view Core.Files.File_Info as
   --        Core.Dates.Dated Moment => Modified
   --     16#714E_68F0_35E0_EF9D# view Created of Core.Files.File_Info as
   --        Core.Dates.Dated Moment => Created
   --
   --  each on one line, the first a default view, the second a named one.
   --  Petal gives a command bounded by a record the default view of the
   --  records it reads as that record: in a pipeline, the records of the
   --  stage before it, by name, and from a file, the records that the
   --  list's header names, by type id. Named views aren't chosen yet, so
   --  they are passed over. A line that isn't a view is passed over too.
   --
   --  The table also gives the columns that a record's table shows at
   --  the console by default (#1403), from interfaces/columns.txt, after
   --  the record's type id:
   --
   --     16#714E_68F0_35E0_EF9D# columns Core.Files.File_Info
   --        name,kind,size,modified
   --
   --  on one line, the fields separated by commas, with no spaces.

   pragma Pure (Petal.Views);

   type Lookup_Result is
     (Found,
      --  One default view, or the bound itself, which needs none.
      No_View,
      --  No default view of the source as the bound.
      Ambiguous);
      --  More than one default view of the source as the bound.

   procedure Find
     (Table  : String;
      Source : String;
      Bound  : String;
      Result : out Lookup_Result;
      First  : out Positive;
      Last   : out Natural);
   --  Look up the default view of the records Source as Bound in Table,
   --  the text of //system/views. Names are compared without regard to
   --  case. If Result is Found, Table (First .. Last) is the view's
   --  fields, as Rose.Lists.Any.Views.Set reads them: empty if Source is
   --  Bound, or if the view gives no field. A line need not start with
   --  a type id here.

   procedure Find_Id
     (Table        : String;
      Source_Id    : Interfaces.Unsigned_64;
      Bound        : String;
      Result       : out Lookup_Result;
      First        : out Positive;
      Last         : out Natural;
      Source_First : out Positive;
      Source_Last  : out Natural);
   --  As Find, for the records whose type id is Source_Id: the default
   --  view of a line that starts with that id. If Result is Found,
   --  Table (Source_First .. Source_Last) is the source record's name,
   --  as the line gives it; it is empty if no line has the id. A record
   --  that is Bound itself has no line, and is No_View here: the caller
   --  knows the bound's own type id, if it needs it.

   procedure Find_Columns
     (Table  : String;
      Source : String;
      Found  : out Boolean;
      First  : out Positive;
      Last   : out Natural);
   --  Look up the default columns of the table of Source's records in
   --  Table, comparing names without regard to case. If Found, they are
   --  Table (First .. Last), as render's Columns takes them. The first
   --  line for Source counts, and a record with none shows every field.

   procedure Find_Columns_Id
     (Table     : String;
      Source_Id : Interfaces.Unsigned_64;
      Found     : out Boolean;
      First     : out Positive;
      Last      : out Natural);
   --  As Find_Columns, for the records whose type id is Source_Id: a
   --  columns line that starts with that id.

   function Is_Id (Word : String) return Boolean;
   --  Word is a type id, as 16#714E_68F0_35E0_EF9D#.

   function Id_Value (Word : String) return Interfaces.Unsigned_64
     with Pre => Is_Id (Word);
   --  The type id that Word is.

end Petal.Views;
