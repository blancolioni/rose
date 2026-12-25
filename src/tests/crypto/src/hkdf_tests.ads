procedure HKDF_Tests
  (Path     : String;
   Failures : in out Natural);
--  Check Rose.Crypto.HKDF (#1855) against Wycheproof's HKDF vectors with
--  SHA-256 and SHA-384, which wycheproof.py converts into the file at
--  Path: Extract and then Expand, also with the output asked for in two
--  parts, and that a length HKDF can't make is refused. Failures counts
--  the checks that fail.
