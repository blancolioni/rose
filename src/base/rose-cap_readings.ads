with Rose.Limits;
with Rose.Words;

--  What the kernel says about each cap that a process holds, for
--  observing it (ADR 0054, section 3; #1266). Init's Process_Caps cap
--  fills a page of these, for the observe server. The process whose caps
--  they are learns nothing from it: a holder never describes its own caps.

package Rose.Cap_Readings is

   Reading_Bytes : constant := 32;

   type Cap_Reading is
      record
         Slot        : Rose.Words.Word_32;
         Cap_Type    : Rose.Words.Word_8;
         Endpoint    : Rose.Words.Word_8;
         Flags       : Rose.Words.Word_16;
         Endpoint_Id : Rose.Words.Word_64;
         Server      : Rose.Words.Word_64;
         Identifier  : Rose.Words.Word_32;
         Reserved    : Rose.Words.Word_32;
      end record
     with Pack, Size => Reading_Bytes * 8;
   --  Slot is the cap's number in the process's table. Cap_Type is the
   --  position of its Rose.Capabilities.Layout.Capability_Type, and
   --  Endpoint the endpoint index in its header: for an endpoint or
   --  receive cap, the index in the serving process's table of
   --  endpoints, and for a kernel cap, which of the kernel's endpoints it
   --  is. Flags is a set of the flags below.
   --
   --  For a cap that names a process (an endpoint, receive, reply or
   --  process cap), Server is that process's object id and Identifier
   --  says which of its objects the cap reaches. For an endpoint or
   --  receive cap, Endpoint_Id is the endpoint id that the server
   --  registered at the index: its interface and operation, or 0 if the
   --  server has gone. All three are 0 for any other kind of cap.

   Readings_Per_Page : constant := Rose.Limits.Page_Size / Reading_Bytes;

   type Cap_Reading_Array is
     array (1 .. Readings_Per_Page) of Cap_Reading
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  Flags.

   Read_Flag       : constant := 1;
   Write_Flag      : constant := 2;
   Execute_Flag    : constant := 4;
   Single_Use_Flag : constant := 8;

   Valid_Flag      : constant := 16;
   --  The cap would still work if it were invoked: what it was derived
   --  from hasn't been revoked, the process it names is still there, and
   --  for an endpoint cap, the endpoint is still registered and the cap
   --  hasn't been rescinded since it was made.

end Rose.Cap_Readings;
