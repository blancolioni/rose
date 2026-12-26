procedure Certificate_Tests (Path : String);
--  Rose.X509 (#1861) with the certificates of x509.txt, the file that Path
--  names: each certificate's fields as openssl reads them, each signature
--  verified with its issuer's key, every truncation of each certificate
--  refused and every change of one byte decoded without a failed check,
--  and each malformed certificate refused with the right Status.
