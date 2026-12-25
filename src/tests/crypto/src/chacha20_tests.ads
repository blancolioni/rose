procedure ChaCha20_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.ChaCha20 (#1871) against RFC 8439's vectors, which
--  rfc8439.py converts into the file at Path: each one encrypted,
--  decrypted, as keystream, in two calls, and through the block function
--  when it is one block; and the limit of the block counter. Failures
--  counts the checks that fail.
