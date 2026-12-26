procedure Session_Tests (Directory : String);
--  Check Rose.TLS.Client (#1864) by replaying the sessions with openssl
--  s_server that record.py recorded in Directory: each exactly, byte for
--  byte, and some with other trust anchors, another time, or the server's
--  flight changed and protected again.
