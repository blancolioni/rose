with Rose.Capabilities;

package Names_Server is

   --  The server of Rose.Core.Names (#1396): a table of named
   --  directories, which petal fills through the Directory_Names_Admin
   --  object, and which commands look in through the Directory_Names
   --  object (ADR 0045, section 3).

   Max_Names       : constant := 32;
   Max_Name_Length : constant := 32;
   --  The most names the table holds, and the longest name.

   procedure Create_Server
     (Admin : out Rose.Capabilities.Capability;
      Names : out Rose.Capabilities.Capability);
   --  Attach the two objects, and return the caps of their
   --  Directory_Names_Admin and Directory_Names interfaces.

   procedure Start_Server;
   --  Serve, and never return.

end Names_Server;
