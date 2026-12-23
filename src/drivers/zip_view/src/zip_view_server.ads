with Rose.Capabilities;

package Zip_View_Server is

   --  The server of Rose.Core.Zip_View: a view of another file's bytes as
   --  a zip archive (ADR 0074, section 9), read-only. The archive's tree
   --  is Zip_Tree_Sources's, as the zip command's is, and the view is its
   --  root. The bytes are read through readers that the view opens on the
   --  source for each read, and releases at once, so that it holds none
   --  when its bank is destroyed, which is how its asker ends it.

   procedure Create_Server
     (Source : Rose.Capabilities.Capability;
      View   : out Rose.Capabilities.Capability);
   --  Serve a view of Source, a Files.File interface cap, and return the
   --  cap of the view's Archives.Zip_Archive interface.

   procedure Start_Server;
   --  Serve, and never return.

end Zip_View_Server;
