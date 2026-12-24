#!/usr/bin/env python3
"""Turn Wycheproof's RSA signature vectors into vectors/rsa.txt (#1859).

    python3 wycheproof.py WYCHEPROOF_DIR > vectors/rsa.txt

WYCHEPROOF_DIR holds the JSON files of
https://github.com/C2SP/wycheproof/tree/main/testvectors_v1 named below.
crypto_test verifies a digest, not a message, so this computes each
message's digest with hashlib. The output has one line for each key and
for each test:

    key MODULUS EXPONENT
    pkcs1 HASH NAME DIGEST SIGNATURE RESULT
    pss HASH SALT NAME DIGEST SIGNATURE RESULT

in hex, with "-" for an empty signature. RESULT is valid, invalid or
acceptable; Rose.Crypto.RSA must reject an acceptable one, because it
accepts only the exact encoding.
"""

import hashlib
import json
import os
import sys

SIZES = (2048, 3072, 4096)
PKCS1_HASHES = ("sha256", "sha384", "sha512")
PSS_HASHES = ("sha256",)


def emit(out, kind, prefix, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    for group in data["testGroups"]:
        hash_name = group["sha"].replace("-", "").lower()
        key = group["publicKey"]
        out.write("key %s %s\n" % (key["modulus"], key["publicExponent"]))
        if kind == "pss":
            if group["mgfSha"] != group["sha"]:
                raise ValueError("%s: MGF1 hash differs" % path)
            head = "pss %s %d" % (hash_name, group["sLen"])
        else:
            head = "pkcs1 %s" % hash_name
        for test in group["tests"]:
            digest = hashlib.new(hash_name, bytes.fromhex(test["msg"]))
            out.write("%s %s-%d %s %s %s\n" % (
                head, prefix, test["tcId"], digest.hexdigest(),
                test["sig"] or "-", test["result"]))


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: wycheproof.py WYCHEPROOF_DIR")
    source = sys.argv[1]
    out = sys.stdout
    out.write("# Converted by wycheproof.py from Wycheproof's test vectors"
              " (Apache 2.0); see README.\n")
    for size in SIZES:
        for hash_name in PKCS1_HASHES:
            name = "rsa_signature_%d_%s_test.json" % (size, hash_name)
            emit(out, "pkcs1", "%d-%s" % (size, hash_name),
                 os.path.join(source, name))
    for size in SIZES:
        for hash_name in PSS_HASHES:
            name = "rsa_pss_%d_%s_mgf1_32_test.json" % (size, hash_name)
            emit(out, "pss", "pss-%d-%s" % (size, hash_name),
                 os.path.join(source, name))


if __name__ == "__main__":
    main()
