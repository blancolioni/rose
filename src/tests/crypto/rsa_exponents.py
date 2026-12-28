#!/usr/bin/env python3
"""RSA keys with unusual public exponents, and their signatures (#2343).

    python3 rsa_exponents.py > vectors/rsa_exponents.txt

Rose.Crypto.RSA takes exponents of at most 33 bits (Max_Exponent_Bits),
which every exponent in use has, 65537 among them. This makes two 2048-bit
keys from a fixed seed, one with a 33-bit exponent and one with a 41-bit
one, and signs the same message with each, with PKCS #1 v1.5 and with PSS
(SHA-256, MGF1 with SHA-256, a 32-byte salt), as rsa.txt's vectors are.
The 33-bit key's signatures must verify, so that the cap isn't too tight,
and the 41-bit key's must not, though they are correct: Rose refuses the
key. The output is in rsa.txt's format, which rsa_tests.adb reads.

Only Python's standard library: the primes are found with Miller-Rabin
from random.Random with a fixed seed, so the output is the same each
time.
"""

import hashlib
import random

SEED = 2343
BITS = 2048
MESSAGE = b"Rose.Crypto.RSA: an exponent of more than 33 bits (#2343)"

SHA256_PREFIX = bytes.fromhex("3031300d060960864801650304020105000420")


def is_probable_prime(n, rng):
    if n < 2:
        return False
    for p in (2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37):
        if n % p == 0:
            return n == p
    d, r = n - 1, 0
    while d % 2 == 0:
        d //= 2
        r += 1
    for _ in range(40):
        a = rng.randrange(2, n - 1)
        x = pow(a, d, n)
        if x in (1, n - 1):
            continue
        for _ in range(r - 1):
            x = pow(x, 2, n)
            if x == n - 1:
                break
        else:
            return False
    return True


def prime(bits, e, rng):
    while True:
        p = rng.getrandbits(bits) | (3 << (bits - 2)) | 1
        if (p - 1) % e != 0 and is_probable_prime(p, rng):
            return p


def key(e, rng):
    while True:
        p = prime(BITS // 2, e, rng)
        q = prime(BITS // 2, e, rng)
        n = p * q
        phi = (p - 1) * (q - 1)
        if p != q and n.bit_length() == BITS:
            try:
                return n, pow(e, -1, phi)
            except ValueError:
                continue


def mgf1(seed, length):
    out = b""
    counter = 0
    while len(out) < length:
        out += hashlib.sha256(seed + counter.to_bytes(4, "big")).digest()
        counter += 1
    return out[:length]


def pkcs1(n, d, digest):
    k = (n.bit_length() + 7) // 8
    t = SHA256_PREFIX + digest
    em = b"\x00\x01" + b"\xff" * (k - len(t) - 3) + b"\x00" + t
    return pow(int.from_bytes(em, "big"), d, n).to_bytes(k, "big")


def pss(n, d, digest, rng):
    k = (n.bit_length() + 7) // 8
    em_bits = n.bit_length() - 1
    em_len = (em_bits + 7) // 8
    salt = bytes(rng.getrandbits(8) for _ in range(32))
    h = hashlib.sha256(b"\x00" * 8 + digest + salt).digest()
    db = b"\x00" * (em_len - 32 - 32 - 2) + b"\x01" + salt
    masked = bytes(a ^ b for a, b in zip(db, mgf1(h, len(db))))
    unused = 8 * em_len - em_bits
    masked = bytes([masked[0] & (0xFF >> unused)]) + masked[1:]
    em = masked + h + b"\xbc"
    return pow(int.from_bytes(em, "big"), d, n).to_bytes(k, "big")


def main():
    rng = random.Random(SEED)
    digest = hashlib.sha256(MESSAGE).digest()
    print("# Made by rsa_exponents.py (#2343): keys with a 33-bit exponent,"
          " whose signatures")
    print("# verify, and a 41-bit one, which Rose.Crypto.RSA refuses.")
    for e, result in ((2 ** 32 + 15, "valid"), (2 ** 40 + 15, "invalid")):
        n, d = key(e, rng)
        name = "exponent-%d-bits" % e.bit_length()
        k = (n.bit_length() + 7) // 8
        print("key %s %s" % (n.to_bytes(k, "big").hex(),
                             e.to_bytes((e.bit_length() + 7) // 8,
                                        "big").hex()))
        print("pkcs1 sha256 %s-pkcs1 %s %s %s"
              % (name, digest.hex(), pkcs1(n, d, digest).hex(), result))
        print("pss sha256 32 %s-pss %s %s %s"
              % (name, digest.hex(), pss(n, d, digest, rng).hex(), result))


main()
