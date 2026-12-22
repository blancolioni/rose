with Rose.Capabilities;

package Count_File_Server is

   --  The server of Rose.Core.Count_File: another file, served again as a
   --  Counted_File, which counts the bytes that its readers read (#1932).

   procedure Create_Server
     (Source  : Rose.Capabilities.Capability;
      Counted : out Rose.Capabilities.Capability);
   --  Serve Source, a Files.File interface cap, again, and return the
   --  cap of the Counted_File interface.

   procedure Start_Server;
   --  Serve, and never return.

end Count_File_Server;
