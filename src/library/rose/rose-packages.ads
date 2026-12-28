--  Rose.Packages: reading and checking a package before anything is
--  installed from it (ADR 0077, sections 1, 5 and 9; #2073).
--
--  A package is a zip archive with a manifest, a signature, and the
--  entries that the manifest lists with their SHA-256 hashes. These
--  packages read what the caller gives them, and never the archive: the
--  caller reads its entries, through the zip tree (ADR 0074) on Rose or
--  on the host, and passes their text, bytes and hashes. A caller checks
--  a package in this order, and installs nothing unless every step
--  passes:
--
--  1. The manifest: Manifests.To_Manifest, and Manifests.Is_Valid.
--  2. The signature: Signatures.Check, of the manifest's text, with the
--     keys that the layer trusts.
--  3. Each entry of the archive but "manifest" and "signature": it must
--     be one that Manifests.Find_Entry finds, with the hash that
--     Manifests.Entry_Hash gives.
--  4. Each of the manifest's entries must be in the archive, so the
--     archive has Manifests.Entry_Count entries, and these two.
--
--  A package that comes from a source is found in the source's index
--  first (section 7; #2388): Indexes.To_Index and Indexes.Is_Valid, then
--  Indexes.Check_Signature, of index.signature, with the source's keys.
--  The archive's bytes must have the hash that Indexes.Archive_Hash
--  gives before the steps above.
--
--  The rules are those of scripts/package-format.py, which make-package
--  and check-package use, and scripts/test-packages checks that the two
--  agree.

package Rose.Packages is

   pragma Pure;

end Rose.Packages;
