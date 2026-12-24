procedure ECDSA_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.ECDSA (#1860) against Wycheproof's vectors, which
--  wycheproof.py converts into the file at Path, and against keys,
--  signatures and encodings that break its rules. Failures counts the
--  checks that fail.
