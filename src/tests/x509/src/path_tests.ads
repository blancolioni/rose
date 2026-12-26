procedure Path_Tests (Directory : String);
--  Rose.X509.Paths (#1862) with the cases of paths.txt in Directory: each
--  chain, its anchors, host and time, and the outcome Validate should
--  give. The certificates are in Directory/paths and Directory/certs.
