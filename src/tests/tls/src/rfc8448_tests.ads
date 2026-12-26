procedure RFC8448_Tests (Path : String);
--  Replay the handshake of RFC 8448, section 3, from the file that
--  rfc8448.py writes, through Rose.TLS (#1863): every secret, traffic key
--  and Finished, the transcript hash at each message, and the plaintext
--  records and the handshake messages in them.
