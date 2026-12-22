with Rose.Capabilities;

package Open_Hold_Server is

   --  The server of Open_Hold, for the restore test of open calls
   --  (#1068), which Hold_Open_Server and Hold_Open_Lost share. Wait is
   --  deferred until Answer.

   procedure Create_Server (Held : out Rose.Capabilities.Capability);
   --  Serve Open_Hold, whose cap is Held.

   procedure Start_Server;
   --  Serve. It does not return.

end Open_Hold_Server;
