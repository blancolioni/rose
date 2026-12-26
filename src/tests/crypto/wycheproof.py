#!/usr/bin/env python3
"""Turn Wycheproof's signature vectors into the files in vectors/.

    python3 wycheproof.py rsa WYCHEPROOF_DIR > vectors/rsa.txt
    python3 wycheproof.py ecdsa WYCHEPROOF_DIR > vectors/ecdsa.txt
    python3 wycheproof.py hkdf WYCHEPROOF_DIR > vectors/hkdf.txt
    python3 wycheproof.py chacha20_poly1305 WYCHEPROOF_DIR \
        > vectors/chacha20_poly1305.txt
    python3 wycheproof.py aes_gcm WYCHEPROOF_DIR >> vectors/aes_gcm.txt
    python3 wycheproof.py x25519 WYCHEPROOF_DIR > vectors/x25519.txt

WYCHEPROOF_DIR holds the JSON files of
https://github.com/C2SP/wycheproof/tree/main/testvectors_v1 named below.
crypto_test verifies a digest, not a message, so this computes each
message's digest with hashlib. The output has one line for each key and
for each test. For RSA (#1859):

    key MODULUS EXPONENT
    pkcs1 HASH NAME DIGEST SIGNATURE RESULT
    pss HASH SALT NAME DIGEST SIGNATURE RESULT

and for ECDSA (#1860), with the key an uncompressed point and FORMAT der
or p1363:

    eckey CURVE POINT
    ecdsa FORMAT NAME DIGEST SIGNATURE RESULT

in hex, with "-" for an empty signature. RESULT is valid, invalid or
acceptable; Rose.Crypto.RSA must reject an acceptable one, because it
accepts only the exact encoding.

For HKDF (#1855), with "-" for empty bytes:

    hkdf HASH NAME IKM SALT INFO SIZE OKM

where OKM is "-" when SIZE is more than HKDF can make, which is what
Wycheproof's invalid HKDF tests are.

For ChaCha20-Poly1305 (#1856), with "-" for empty bytes:

    aead NAME KEY NONCE AAD PLAINTEXT CIPHERTEXT TAG
    aead-invalid NAME KEY NONCE AAD PLAINTEXT CIPHERTEXT TAG

where an invalid one must not open. Tests with a nonce that isn't 12
bytes are left out: Rose.Crypto.ChaCha20_Poly1305 takes no other.

For AES-GCM (#1857), appended to the vectors from NIST that nist_gcm.py
writes, only the tests with 128-bit and 256-bit keys, a 96-bit IV and a
128-bit tag, which are what Rose.Crypto.AES_GCM does:

    aes_gcm NAME KEY IV AAD PLAINTEXT CIPHERTEXT TAG RESULT

with "-" for no bytes, and RESULT valid or invalid.

For X25519 (#1858):

    x25519 NAME PRIVATE PUBLIC SHARED

Wycheproof marks each X25519 test valid or acceptable, and none invalid:
RFC 7748 gives every public key a result, even a point of small order,
whose shared secret is all zeros. Rose.Crypto.X25519 must give SHARED
for every one, and Shared_Secret must refuse the all-zero ones.
"""

import hashlib
import json
import os
import sys

SIZES = (2048, 3072, 4096)
PKCS1_HASHES = ("sha256", "sha384", "sha512")
PSS_FILES = (
    (2048, "sha256", 32),
    (3072, "sha256", 32),
    (4096, "sha256", 32),
    (2048, "sha384", 48),
    (4096, "sha384", 48),
    (4096, "sha512", 64),
)
HKDF_HASHES = (("sha256", 32), ("sha384", 48))
ECDSA_FILES = (
    ("secp256r1", "sha256", "der"),
    ("secp256r1", "sha512", "der"),
    ("secp384r1", "sha384", "der"),
    ("secp384r1", "sha256", "der"),
    ("secp384r1", "sha512", "der"),
    ("secp256r1", "sha256", "p1363"),
    ("secp384r1", "sha384", "p1363"),
)
CURVES = {"secp256r1": "p256", "secp384r1": "p384"}
AES_GCM_KEY_SIZES = (128, 256)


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


def emit_ecdsa(out, curve, hash_name, form, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    prefix = "%s-%s-%s" % (CURVES[curve], hash_name, form)
    for group in data["testGroups"]:
        key = group["publicKey"]
        if key["curve"] != curve:
            raise ValueError("%s: curve %s" % (path, key["curve"]))
        if group["sha"].replace("-", "").lower() != hash_name:
            raise ValueError("%s: hash %s" % (path, group["sha"]))
        out.write("eckey %s %s\n" % (CURVES[curve], key["uncompressed"]))
        for test in group["tests"]:
            digest = hashlib.new(hash_name, bytes.fromhex(test["msg"]))
            out.write("ecdsa %s %s-%d %s %s %s\n" % (
                form, prefix, test["tcId"], digest.hexdigest(),
                test["sig"] or "-", test["result"]))


def emit_hkdf(out, hash_name, length, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    for group in data["testGroups"]:
        for test in group["tests"]:
            too_long = test["size"] > 255 * length
            if too_long != (test["result"] == "invalid"):
                raise ValueError("%s: test %d" % (path, test["tcId"]))
            out.write("hkdf %s hkdf-%s-%d %s %s %s %d %s\n" % (
                hash_name, hash_name, test["tcId"], test["ikm"] or "-",
                test["salt"] or "-", test["info"] or "-", test["size"],
                "-" if too_long else test["okm"]))


def emit_aead(out, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    for group in data["testGroups"]:
        if group["ivSize"] != 96:
            continue
        if group["keySize"] != 256 or group["tagSize"] != 128:
            raise ValueError("%s: key or tag size" % path)
        for test in group["tests"]:
            if test["result"] not in ("valid", "invalid"):
                raise ValueError("%s: test %d" % (path, test["tcId"]))
            out.write("%s chacha20-poly1305-%d %s %s %s %s %s %s\n" % (
                "aead" if test["result"] == "valid" else "aead-invalid",
                test["tcId"], test["key"], test["iv"], test["aad"] or "-",
                test["msg"] or "-", test["ct"] or "-", test["tag"]))


def emit_aes_gcm(out, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    for group in data["testGroups"]:
        if (group["keySize"] not in AES_GCM_KEY_SIZES
                or group["ivSize"] != 96 or group["tagSize"] != 128):
            continue
        for test in group["tests"]:
            if test["result"] not in ("valid", "invalid"):
                raise ValueError("%s: test %d" % (path, test["tcId"]))
            out.write("aes_gcm aes-gcm-%d %s %s %s %s %s %s %s\n" % (
                test["tcId"], test["key"], test["iv"], test["aad"] or "-",
                test["msg"] or "-", test["ct"] or "-", test["tag"],
                test["result"]))


def emit_x25519(out, path):
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    for group in data["testGroups"]:
        if group["curve"] != "curve25519":
            raise ValueError("%s: curve %s" % (path, group["curve"]))
        for test in group["tests"]:
            if test["result"] not in ("valid", "acceptable"):
                raise ValueError("%s: test %d" % (path, test["tcId"]))
            out.write("x25519 x25519-%d %s %s %s\n" % (
                test["tcId"], test["private"], test["public"],
                test["shared"]))


def main():
    kinds = ("rsa", "ecdsa", "hkdf", "chacha20_poly1305", "aes_gcm",
             "x25519")
    if len(sys.argv) != 3 or sys.argv[1] not in kinds:
        sys.exit("usage: wycheproof.py"
                 " rsa|ecdsa|hkdf|chacha20_poly1305|aes_gcm|x25519"
                 " WYCHEPROOF_DIR")
    kind, source = sys.argv[1], sys.argv[2]
    out = sys.stdout
    out.write("# Converted by wycheproof.py from Wycheproof's test vectors"
              " (Apache 2.0); see README.\n")
    if kind == "aes_gcm":
        emit_aes_gcm(out, os.path.join(source, "aes_gcm_test.json"))
        return
    if kind == "x25519":
        emit_x25519(out, os.path.join(source, "x25519_test.json"))
        return
    if kind == "ecdsa":
        for curve, hash_name, form in ECDSA_FILES:
            name = "ecdsa_%s_%s%s_test.json" % (
                curve, hash_name, "_p1363" if form == "p1363" else "")
            emit_ecdsa(out, curve, hash_name, form,
                       os.path.join(source, name))
        return
    if kind == "hkdf":
        for hash_name, length in HKDF_HASHES:
            emit_hkdf(out, hash_name, length, os.path.join(
                source, "hkdf_%s_test.json" % hash_name))
        return
    if kind == "chacha20_poly1305":
        emit_aead(out, os.path.join(source, "chacha20_poly1305_test.json"))
        return
    for size in SIZES:
        for hash_name in PKCS1_HASHES:
            name = "rsa_signature_%d_%s_test.json" % (size, hash_name)
            emit(out, "pkcs1", "%d-%s" % (size, hash_name),
                 os.path.join(source, name))
    for size, hash_name, salt in PSS_FILES:
        name = "rsa_pss_%d_%s_mgf1_%d_test.json" % (size, hash_name, salt)
        emit(out, "pss", "pss-%d-%s" % (size, hash_name),
             os.path.join(source, name))


if __name__ == "__main__":
    main()
