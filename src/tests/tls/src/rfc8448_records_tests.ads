procedure RFC8448_Records_Tests (Path : String);
--  Seal and open every protected record of an RFC 8448 trace, from the
--  file that rfc8448.py writes for one of its sections, with
--  Rose.TLS.Records (#1863): each must seal to the bytes of the trace,
--  open to its plaintext, and be refused once changed.
