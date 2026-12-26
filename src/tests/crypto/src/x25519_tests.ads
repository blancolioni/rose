procedure X25519_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.X25519 (#1858) against RFC 7748's vectors: the two
--  of section 5.2, the iterated one after 1 and 1,000 steps, and the key
--  exchange of section 6.1; and against Wycheproof's X25519 vectors,
--  which wycheproof.py converts into the file at Path, that Shared_Secret
--  refuses the all-zero secrets among them. Failures counts the checks
--  that fail.
