package Petal.Views is

   --  The views that a command with a bound reads its records through
   --  (ADR 0048, section 5; #1343). //system/views lists the views that
   --  the interfaces declare, one to a line, as idle --list-views writes
   --  them:
   --
   --     view Core.Files.File_Info as Core.Dates.Dated Moment => Modified
   --     view Created of Core.Files.File_Info as Core.Dates.Dated ...
   --
   --  the first a default view, the second a named one. In a pipeline,
   --  petal gives a command bounded by a record the default view of the
   --  records of the stage before it as that record. Named views aren't
   --  chosen yet, so they are passed over.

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
   --  Bound, or if the view gives no field.

end Petal.Views;
