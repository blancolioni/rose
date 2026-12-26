procedure Client_Tests (Directory : String);
--  Check Rose.TLS.Client (#1864) against the handshake of RFC 8448,
--  section 3, and the sessions with openssl s_server recorded in
--  Directory.
