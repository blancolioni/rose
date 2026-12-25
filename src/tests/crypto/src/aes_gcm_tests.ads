procedure AES_GCM_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.AES_GCM (#1857) against NIST's and Wycheproof's
--  AES-GCM vectors, which nist_gcm.py and wycheproof.py convert into the
--  file at Path. A valid vector is sealed and opened, and opening it
--  with its tag, ciphertext or associated data changed must fail and
--  leave the data as it was; an invalid one must not open, and must also
--  leave the data as it was. Failures counts the checks that fail.
