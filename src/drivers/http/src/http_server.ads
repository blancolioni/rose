with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Http_Server is

   --  The server of Rose.Core.Http (ADR 0057, section 3): Network.HTTP,
   --  the scheme objects that Get_Scheme and Get_Secure_Scheme make (ADR
   --  0071, section 3), the URL objects that their Get_Readable makes,
   --  each a Streams.Readable whose readers are transfers in http_reader
   --  processes (section 4), and those that their Get_Writable makes,
   --  each a Streams.Writable whose targets are PUTs in http_writer
   --  processes (section 7), and the removals that their Get_Removable
   --  launches http_writer for, each a DELETE (section 8). A new version
   --  of the program can take over from a running one (ADR 0032, #1094),
   --  with every scheme and URL.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The server's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Reader_Launch   : Rose.Capabilities.Capability;
      Writer_Launch   : Rose.Capabilities.Capability;
      Service         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Keep Create_Signal, Random, Clock, Reader_Launch and Writer_Launch,
   --  which each transfer needs (Random and Clock for https, ADR 0071),
   --  and return the Network.HTTP cap, and the Replaceable cap, Control.
   --  One that took over attaches Network.HTTP, and the schemes and URLs
   --  that the old version made, with the identifiers that holders' caps
   --  name. Cap_Set_Service is the cap set server's Constructor, for the
   --  handover.

   procedure Start_Server;
   --  Serve, for good.

end Http_Server;
