with Rose.Capabilities;

package Kinds_Server is

   --  The server of Rose.Core.Kinds: one table of the kinds of file
   --  (ADR 0047, section 1), served through Files.Kind_Registry.

   procedure Create_Server (Registry : out Rose.Capabilities.Capability);
   --  Attach the table, which is empty, and return its Kind_Registry cap.

   procedure Start_Server;
   --  Serve, and never return.

end Kinds_Server;
