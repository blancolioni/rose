with Rose.Capabilities;

package Render_Server is

   --  The server of Rose.Core.Render: one writer, which takes a list of
   --  records, and writes it to standard output as text (ADR 0049).

   procedure Create_Server
     (Canonical : Boolean;
      Columns   : String;
      Clock     : Rose.Capabilities.Capability;
      Input     : out Rose.Capabilities.Capability);
   --  Attach the writer, and return its Releasable_Writer cap. With
   --  Canonical, each record is written as a JSON line as it arrives;
   --  otherwise the records are written as a table when the writer is
   --  released, with its times as short as Clock allows, and the columns
   --  that Columns names, or every field if it is "" (#1403). Clock is
   --  the clock's Clock interface, or the null cap.

   procedure Start_Server;
   --  Serve, and never return.

end Render_Server;
