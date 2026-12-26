#!/usr/bin/env python3
"""Turn NIST's CAVP AES-GCM vectors into lines of vectors/aes_gcm.txt
(#1857).

    python3 nist_gcm.py NIST_DIR > vectors/aes_gcm.txt
    python3 wycheproof.py aes_gcm WYCHEPROOF_DIR >> vectors/aes_gcm.txt

NIST_DIR holds gcmEncryptExtIV128.rsp and gcmEncryptExtIV256.rsp from
gcmtestvectors.zip (see README). Only the sections with a 96-bit IV and
a 128-bit tag are kept, which are what Rose.Crypto.AES_GCM does, and of
each of those only the first COUNTS vectors, to keep the file small.
Each line is

    aes_gcm NAME KEY IV AAD PLAINTEXT CIPHERTEXT TAG valid

in hex, with "-" for no bytes.
"""

import os
import sys

COUNTS = 3


def sections(path):
    """Each vector of the file, with the parameters of its section."""
    params = {}
    vector = {}
    with open(path, encoding="ascii") as f:
        for raw in f:
            line = raw.strip()
            if line.startswith("[") and line.endswith("]"):
                name, value = line[1:-1].split("=")
                params[name.strip()] = int(value)
            elif "=" in line:
                name, value = line.split("=", 1)
                vector[name.strip()] = value.strip()
                if name.strip() == "Tag":
                    yield dict(params), vector
                    vector = {}


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: nist_gcm.py NIST_DIR")
    out = sys.stdout
    out.write("# Converted by nist_gcm.py from NIST's CAVP GCM vectors;"
              " see README.\n")
    for bits in (128, 256):
        path = os.path.join(sys.argv[1], "gcmEncryptExtIV%d.rsp" % bits)
        for params, v in sections(path):
            if params["Keylen"] != bits:
                raise ValueError("%s: key length" % path)
            if params["IVlen"] != 96 or params["Taglen"] != 128:
                continue
            count = int(v["Count"])
            if count >= COUNTS:
                continue
            if len(v["PT"]) != len(v["CT"]):
                raise ValueError("%s: count %d" % (path, count))
            out.write("aes_gcm nist-%d-%d-%d-%d %s %s %s %s %s %s valid\n" % (
                bits, params["PTlen"], params["AADlen"], count,
                v["Key"], v["IV"], v["AAD"] or "-", v["PT"] or "-",
                v["CT"] or "-", v["Tag"]))


if __name__ == "__main__":
    main()
