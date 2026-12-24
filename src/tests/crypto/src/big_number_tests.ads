procedure Big_Number_Tests (Failures : in out Natural);
--  Check Rose.Crypto.Big_Numbers (#1859) on numbers whose answers are
--  known: Fermat's little theorem modulo the primes 2 ** 127 - 1 and
--  P-256's, conversions to and from bytes, and wrapping in Add and
--  Subtract. Failures counts the checks that fail.
