package Tests.Server is

   function Instance_Test return Boolean;
   --  The table of an instanced server in user programs (#500): the caps
   --  of three thousand objects, two endpoints each, well past the 1024
   --  entries that a boot module's table holds, all found again; the
   --  first cap set for an endpoint is the one found; and objects removed
   --  from a second table are gone while the others stay.

   function Endpoint_Limit_Test return Boolean;
   --  A process can register more than 64 endpoints (#1199): this one
   --  makes 70 more, and a probe's call through the last of them
   --  reaches it and gets its reply. The endpoints stay registered
   --  until the process ends, so the test leaves room for the tests
   --  after it. Skipped without the Create_Endpoint cap, as when
   --  petal runs it.

   function Offset_Buffer_Test return Boolean;
   --  A server sees a lent buffer that starts part way into a page and
   --  crosses into the next where it is, and its writes reach the
   --  caller's buffer and nothing beside it (#1649). Skipped without the
   --  Create_Endpoint cap.

end Tests.Server;
