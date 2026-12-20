with Rose.Capabilities;

package Render_Server is

   --  The server of Rose.Core.Render: one writer, which takes a list of
   --  records, and writes it to standard output as text (ADR 0049).

   procedure Create_Server
     (Canonical : Boolean;
      Columns   : String;
      Defaults  : String;
      Input     : out Rose.Capabilities.Capability);
   --  Attach the writer, and return its Releasable_Writer cap. With
   --  Canonical, each record is written as a JSON line as it arrives;
   --  otherwise the records are written as a table when the writer is
   --  released, with its times as short as the clock allows, and the
   --  columns that Columns names (#1403). If Columns is "", they are
   --  Defaults, the record's default columns, leniently: a field the
   --  records lack is passed over, and with none left, or Defaults "",
   --  every field is shown. The clock is Rose.Clock, which the generated
   --  main has opened from the Time.Clock_Service role, unless petal gave
   --  the null cap (#1455).

   procedure Start_Server;
   --  Serve, and never return.

end Render_Server;
