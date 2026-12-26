#!/usr/bin/env python3
"""Key schedule vectors that RFC 8448 doesn't have (#1863).

    python3 schedule.py vectors/rfc8448.txt > vectors/schedule.txt

RFC 8448 uses only TLS_AES_128_GCM_SHA256 and never updates its keys, so
this computes the TLS 1.3 key schedule (RFC 8446, section 7) with Python's
hashlib and hmac for every suite, from fixed inputs. It checks itself
against every line of vectors/rfc8448.txt first. Bytes are in hex:

    schedule SUITE SHARED HELLO_HASH FINISHED_HASH C_HS S_HS C_AP S_AP
    keys SUITE SECRET KEY IV
    finished HASH BASE_KEY TRANSCRIPT_HASH FINISHED_KEY VERIFY_DATA
    update HASH SECRET NEXT
    transcript HASH MESSAGES EXPECTED
    retry HASH CLIENT_HELLO RETRY_REQUEST SECOND_HELLO EXPECTED

HELLO_HASH is the transcript hash to the ServerHello, FINISHED_HASH to
the server's Finished. MESSAGES is handshake messages, one after the
other. For retry, EXPECTED is the transcript hash of the three messages,
with the first ClientHello replaced by its message_hash (section 4.4.1).
"""

import hashlib
import hmac
import sys

SUITES = (
    ("chacha20-poly1305-sha256", "sha256", 32),
    ("aes-128-gcm-sha256", "sha256", 16),
    ("aes-256-gcm-sha384", "sha384", 32),
)


def digest(hash_name, data):
    return hashlib.new(hash_name, data).digest()


def extract(hash_name, salt, ikm):
    length = hashlib.new(hash_name).digest_size
    return hmac.new(salt or bytes(length), ikm, hash_name).digest()


def expand(hash_name, prk, info, length):
    result, block, counter = b"", b"", 1
    while len(result) < length:
        block = hmac.new(prk, block + info + bytes([counter]),
                         hash_name).digest()
        result += block
        counter += 1
    return result[:length]


def hkdf_label(label, context, length):
    full = b"tls13 " + label.encode("ascii")
    return (length.to_bytes(2, "big") + bytes([len(full)]) + full
            + bytes([len(context)]) + context)


def expand_label(hash_name, secret, label, context, length):
    return expand(hash_name, secret, hkdf_label(label, context, length),
                  length)


def schedule(hash_name, shared, hello_hash, finished_hash):
    length = hashlib.new(hash_name).digest_size
    empty = digest(hash_name, b"")
    early = extract(hash_name, b"", bytes(length))
    handshake = extract(
        hash_name, expand_label(hash_name, early, "derived", empty, length),
        shared)
    master = extract(
        hash_name,
        expand_label(hash_name, handshake, "derived", empty, length),
        bytes(length))
    return [expand_label(hash_name, secret, label, context, length)
            for secret, label, context in (
                (handshake, "c hs traffic", hello_hash),
                (handshake, "s hs traffic", hello_hash),
                (master, "c ap traffic", finished_hash),
                (master, "s ap traffic", finished_hash))]


def traffic_keys(hash_name, key_length, secret):
    return (expand_label(hash_name, secret, "key", b"", key_length),
            expand_label(hash_name, secret, "iv", b"", 12))


def finished(hash_name, base_key, transcript_hash):
    length = hashlib.new(hash_name).digest_size
    key = expand_label(hash_name, base_key, "finished", b"", length)
    return key, hmac.new(key, transcript_hash, hash_name).digest()


def message(kind, body):
    return bytes([kind]) + len(body).to_bytes(3, "big") + body


def unhex(text):
    return b"" if text == "-" else bytes.fromhex(text)


def check_rfc8448(path):
    """Check the functions above against RFC 8448's handshake."""
    messages, derived = {}, {}
    shared = None
    with open(path, encoding="ascii") as f:
        for line in f:
            fields = line.split()
            if not fields or fields[0].startswith("#"):
                continue
            kind = fields[0]
            if kind == "message":
                messages[fields[1] + "-" + fields[2]] = unhex(fields[3])
            elif kind == "extract":
                salt, ikm, secret = (unhex(x) for x in fields[2:])
                assert extract("sha256", salt, ikm) == secret, line
                if fields[1] == "handshake":
                    shared = ikm
            elif kind == "derive":
                label = fields[1].replace("_", " ")
                prk, context, info, expanded = (unhex(x) for x in fields[2:])
                assert hkdf_label(label, context, len(expanded)) == info
                assert expand_label("sha256", prk, label, context,
                                    len(expanded)) == expanded, line
                derived.setdefault(label, expanded)
            elif kind == "keys":
                prk, _, key, _, iv = (unhex(x) for x in fields[1:])
                assert traffic_keys("sha256", 16, prk) == (key, iv), line
            elif kind == "finished":
                prk, _, key, _ = (unhex(x) for x in fields[1:])
                assert finished("sha256", prk, b"")[0] == key, line
    order = ["client-ClientHello", "server-ServerHello",
             "server-EncryptedExtensions", "server-Certificate",
             "server-CertificateVerify", "server-Finished"]
    hello_hash = digest("sha256", b"".join(messages[m] for m in order[:2]))
    finished_hash = digest("sha256", b"".join(messages[m] for m in order))
    assert schedule("sha256", shared, hello_hash, finished_hash) == [
        derived[label] for label in ("c hs traffic", "s hs traffic",
                                     "c ap traffic", "s ap traffic")]
    # The server's Finished, from the transcript to its CertificateVerify.
    base = derived["s hs traffic"]
    to_verify = digest("sha256", b"".join(messages[m] for m in order[:5]))
    assert message(20, finished("sha256", base, to_verify)[1]) == \
        messages["server-Finished"]


def fixed(name, length):
    """Bytes that anyone can make again from their name."""
    result, counter = b"", 0
    while len(result) < length:
        result += hashlib.sha256(
            ("%s %d" % (name, counter)).encode("ascii")).digest()
        counter += 1
    return result[:length]


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: schedule.py vectors/rfc8448.txt")
    check_rfc8448(sys.argv[1])
    out = sys.stdout
    out.write("# Made by schedule.py; checked against RFC 8448 first.\n")
    for suite, hash_name, key_length in SUITES:
        length = hashlib.new(hash_name).digest_size
        shared = fixed(suite + " shared", 32)
        hello_hash = digest(hash_name, fixed(suite + " hello", 300))
        finished_hash = digest(hash_name, fixed(suite + " finished", 900))
        secrets = schedule(hash_name, shared, hello_hash, finished_hash)
        out.write("schedule %s %s %s %s %s\n" % (
            suite, shared.hex(), hello_hash.hex(), finished_hash.hex(),
            " ".join(s.hex() for s in secrets)))
        for secret in secrets:
            key, iv = traffic_keys(hash_name, key_length, secret)
            out.write("keys %s %s %s %s\n" % (
                suite, secret.hex(), key.hex(), iv.hex()))
        for secret in secrets[:2]:
            key, verify = finished(hash_name, secret, finished_hash)
            out.write("finished %s %s %s %s %s\n" % (
                hash_name, secret.hex(), finished_hash.hex(), key.hex(),
                verify.hex()))
        secret = secrets[2]
        for _ in range(3):
            following = expand_label(hash_name, secret, "traffic upd", b"",
                                     length)
            out.write("update %s %s %s\n" % (
                hash_name, secret.hex(), following.hex()))
            secret = following

    for hash_name in ("sha256", "sha384"):
        hello = message(1, fixed(hash_name + " client hello", 250))
        retry = message(2, fixed(hash_name + " retry request", 120))
        second = message(1, fixed(hash_name + " second hello", 280))
        messages = hello + retry + second
        out.write("transcript %s %s %s\n" % (
            hash_name, messages.hex(), digest(hash_name, messages).hex()))
        length = hashlib.new(hash_name).digest_size
        replaced = (bytes([254, 0, 0, length]) + digest(hash_name, hello)
                    + retry + second)
        out.write("retry %s %s %s %s %s\n" % (
            hash_name, hello.hex(), retry.hex(), second.hex(),
            digest(hash_name, replaced).hex()))


if __name__ == "__main__":
    main()
