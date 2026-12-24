procedure RSA_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.RSA (#1859) against Wycheproof's vectors, which
--  wycheproof.py converts into the file at Path. A valid signature must
--  verify; an invalid one must not, and nor must an acceptable one, since
--  RSA accepts only the exact encoding. Failures counts the vectors that
--  fail.
