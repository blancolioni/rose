procedure ChaCha20_Poly1305_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.Poly1305 and Rose.Crypto.ChaCha20_Poly1305 (#1856)
--  against the vectors in the file at Path, which rfc8439.py or
--  wycheproof.py writes. A Poly1305 vector is checked in one call and
--  in pieces of every size up to a block. An AEAD vector is sealed and
--  opened, and opening it with a changed tag, ciphertext or AAD must
--  fail and leave the data as it was; an invalid one must not open.
--  Failures counts the checks that fail.
