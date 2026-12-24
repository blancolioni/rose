with Rose.Capabilities;

package Open_Call_Holder is

   --  Hold three open calls across a restore (#1068): two to a persistent
   --  server, which go on, one of them with a buffer that crosses a page
   --  (#2120), and one to a transient server, which the restore ends with
   --  Restarted.

   procedure Create_Server
     (Kept : Rose.Capabilities.Capability;
      Lost : Rose.Capabilities.Capability);
   --  Make an open call to the Wait of Kept and of Lost, the Open_Hold
   --  interfaces of the two servers, and to the Wait_Sum of Kept, and say
   --  so on standard output.

   procedure Start_Server;
   --  Receive the replies to the open calls, which come after a restore,
   --  and say whether they are as they should be. It does not return.

end Open_Call_Holder;
