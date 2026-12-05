package Http is

   pragma Pure;

   --  HTTP, for the http scheme (ADR 0057, #1382). The units below Http
   --  need nothing from Rose, so the host tests ("make test-http" at the
   --  top) build them with the host's own run-time system.

end Http;
