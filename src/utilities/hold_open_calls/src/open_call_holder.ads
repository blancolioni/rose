with Rose.Capabilities;

package Open_Call_Holder is

   --  Hold two open calls across a restore (#1068): one to a persistent
   --  server, which goes on, and one to a transient server, which the
   --  restore ends with Restarted.

   procedure Create_Server
     (Kept : Rose.Capabilities.Capability;
      Lost : Rose.Capabilities.Capability);
   --  Make an open call to the Wait of Kept and of Lost, the Open_Hold
   --  interfaces of the two servers, and say so on standard output.

   procedure Start_Server;
   --  Receive the replies to the open calls, which come after a restore,
   --  and say whether they are as they should be. It does not return.

end Open_Call_Holder;
