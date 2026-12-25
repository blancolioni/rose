"""Convert RFC 8439's test vectors into the lines that crypto_test
reads: ChaCha20's (#1871), and Poly1305's and the AEAD's (#1856).

    python3 rfc8439.py rfc8439.txt > vectors/chacha20.txt
    python3 rfc8439.py rfc8439.txt poly1305 > vectors/poly1305.txt

Each line of chacha20.txt is

    chacha20 NAME KEY NONCE COUNTER PLAINTEXT CIPHERTEXT

with the bytes in hex. A vector of the block function (sections 2.3.2
and A.1) has 64 zero bytes of plaintext, so that its ciphertext is the
serialized block. Each line of poly1305.txt is one of

    poly1305 NAME KEY MESSAGE TAG
    aead NAME KEY NONCE AAD PLAINTEXT CIPHERTEXT TAG

from sections 2.5.2 and A.3, and 2.8.2 and A.5. The Poly1305 key
generation vectors (2.6.2 and A.4) are ChaCha20's block 0, which the
AEAD vectors check on the way.
"""

import re
import sys

DUMP = re.compile(r"^\s*\d{3}\s+((?:[0-9a-f]{2} ?)+)")


def page_lines(text):
    """The RFC's lines, without page breaks, headers and footers."""
    result = []
    for line in text.split("\n"):
        line = line.replace("\f", "")
        if line.startswith("RFC 8439 ") or line.startswith("Nir & Langley"):
            continue
        result.append(line)
    return result


def find(lines, start, pattern):
    """The index of the first line from start that matches pattern."""
    for i in range(start, len(lines)):
        if re.search(pattern, lines[i]):
            return i
    raise ValueError("not found: " + pattern)


def dump(lines, start, label):
    """The bytes of the hex dump that follows label, from start."""
    i = find(lines, start, r"^\s*" + re.escape(label) + r"\s*$") + 1
    data = ""
    while i < len(lines) and not DUMP.match(lines[i]):
        i += 1
    while i < len(lines):
        m = DUMP.match(lines[i])
        if not m:
            if lines[i].strip() == "":
                # A page break can fall inside a dump.
                j = i
                while j < len(lines) and lines[j].strip() == "":
                    j += 1
                if j < len(lines) and DUMP.match(lines[j]) and data:
                    i = j
                    continue
            break
        data += m.group(1).replace(" ", "")
        i += 1
    return data


def colons(lines, start, label):
    """The bytes after "label =", written aa:bb:..., up to a full stop."""
    i = find(lines, start, re.escape(label) + r"\s*=")
    text = lines[i].split("=", 1)[1]
    while "." not in text and ")" not in text:
        i += 1
        text += lines[i]
    text = text.split(".")[0] if ")" not in text else text.split(")")[0]
    return "".join(re.findall(r"[0-9a-f]{2}", text))


def after(lines, start, label):
    """The bytes written aa:bb:... after label, up to a blank line."""
    i = find(lines, start, r"^\s*(o\s+)?" + re.escape(label))
    text = lines[i].split(label, 1)[1]
    i += 1
    while i < len(lines) and lines[i].strip():
        text += lines[i]
        i += 1
    text = re.sub(r"\s", "", text)
    assert re.fullmatch(r"([0-9a-f]{2}:)*[0-9a-f]{2}", text), (label, text)
    return text.replace(":", "")


def rows(lines, start, label):
    """The bytes in rows of "AA BB ..." on the lines after label."""
    i = find(lines, start, r"^\s*" + re.escape(label) + r"\s*$") + 1
    data = ""
    while re.fullmatch(r"\s*([0-9A-F]{2} )*[0-9A-F]{2}\s*", lines[i]):
        data += lines[i].replace(" ", "").lower()
        i += 1
    assert data, label
    return data


def counter(lines, start, label):
    i = find(lines, start, re.escape(label) + r"\s*=\s*\d+")
    return int(re.search(r"=\s*(\d+)", lines[i]).group(1))


def main():
    lines = page_lines(open(sys.argv[1], encoding="ascii").read())
    out = ["# Converted by rfc8439.py from RFC 8439's test vectors; see README."]
    zero_block = "00" * 64

    def line(name, key, nonce, count, plain, cipher):
        assert len(key) == 64 and len(nonce) == 24, name
        assert len(plain) == len(cipher) and plain and cipher, name
        out.append("chacha20 %s %s %s %d %s %s"
                   % (name, key, nonce, count, plain, cipher))

    s = find(lines, 0, r"^2\.3\.2\.\s+Test Vector for the ChaCha20 Block")
    line("rfc8439-2.3.2",
         colons(lines, s, "Key"), colons(lines, s, "Nonce"),
         counter(lines, s, "Block Count"), zero_block,
         dump(lines, s, "Serialized Block:"))

    s = find(lines, 0, r"^2\.4\.2\.\s+Example and Test Vector")
    line("rfc8439-2.4.2",
         colons(lines, s, "Key"), colons(lines, s, "Nonce"),
         counter(lines, s, "Initial Counter"),
         dump(lines, s, "Plaintext Sunscreen:"),
         dump(lines, s, "Ciphertext Sunscreen:"))

    a1 = find(lines, 0, r"^A\.1\.\s+The ChaCha20 Block Functions")
    a2 = find(lines, a1, r"^A\.2\.\s+ChaCha20 Encryption")
    a3 = find(lines, a2, r"^A\.3\.")
    for n in range(1, 6):
        s = find(lines, a1, r"Test Vector #%d:" % n)
        assert s < a2
        line("rfc8439-a.1-%d" % n,
             dump(lines, s, "Key:"), dump(lines, s, "Nonce:"),
             counter(lines, s, "Block Counter"), zero_block,
             dump(lines, s, "Keystream:"))
    for n in range(1, 4):
        s = find(lines, a2, r"Test Vector #%d:" % n)
        assert s < a3
        line("rfc8439-a.2-%d" % n,
             dump(lines, s, "Key:"), dump(lines, s, "Nonce:"),
             counter(lines, s, "Initial Block Counter"),
             dump(lines, s, "Plaintext:"), dump(lines, s, "Ciphertext:"))

    sys.stdout.write("\n".join(out) + "\n")


def main_poly1305():
    lines = page_lines(open(sys.argv[1], encoding="ascii").read())
    out = ["# Converted by rfc8439.py from RFC 8439's Poly1305 and"
           " AEAD test vectors; see README."]

    def mac(name, key, message, tag):
        assert len(key) == 64 and len(tag) == 32 and message, name
        out.append("poly1305 %s %s %s %s" % (name, key, message, tag))

    def aead(name, key, nonce, aad, plain, cipher, tag):
        assert len(key) == 64 and len(nonce) == 24, name
        assert len(tag) == 32 and len(plain) == len(cipher), name
        out.append("aead %s %s %s %s %s %s %s"
                   % (name, key, nonce, aad or "-", plain or "-",
                      cipher or "-", tag))

    s = find(lines, 0, r"^2\.5\.2\.\s+Poly1305 Example and Test Vector")
    mac("rfc8439-2.5.2",
        after(lines, s, "r before clamping:")
        + after(lines, s, "s as an octet string:"),
        dump(lines, s, "Message to be Authenticated:"),
        after(lines, s, "Tag:"))

    a3 = find(lines, 0, r"^A\.3\.\s+Poly1305 Message Authentication Code")
    a4 = find(lines, a3, r"^A\.4\.")
    for n in range(1, 5):
        s = find(lines, a3, r"Test Vector #%d:" % n)
        assert s < a4
        mac("rfc8439-a.3-%d" % n,
            dump(lines, s, "One-time Poly1305 Key:"),
            dump(lines, s, "Text to MAC:"), dump(lines, s, "Tag:"))
    for n in range(5, 12):
        s = find(lines, a3, r"Test Vector #%d:" % n)
        assert s < a4
        mac("rfc8439-a.3-%d" % n,
            rows(lines, s, "R:") + rows(lines, s, "S:"),
            rows(lines, s, "data:"), rows(lines, s, "tag:"))

    s = find(lines, 0, r"^2\.8\.2\.\s+Example and Test Vector for AEAD")
    aead("rfc8439-2.8.2",
         dump(lines, s, "Key:"),
         dump(lines, s, "32-bit fixed-common part:") + dump(lines, s, "IV:"),
         dump(lines, s, "AAD:"), dump(lines, s, "Plaintext:"),
         dump(lines, s, "Ciphertext:"), after(lines, s, "Tag:"))

    s = find(lines, 0, r"^A\.5\.\s+ChaCha20-Poly1305 AEAD Decryption")
    aead("rfc8439-a.5",
         dump(lines, s, "The ChaCha20 Key"), dump(lines, s, "The nonce:"),
         dump(lines, s, "The AAD:"), dump(lines, s, "Plaintext::"),
         dump(lines, s, "Ciphertext:"), dump(lines, s, "Received Tag:"))

    sys.stdout.write("\n".join(out) + "\n")


if len(sys.argv) == 3 and sys.argv[2] == "poly1305":
    main_poly1305()
elif len(sys.argv) == 2:
    main()
else:
    sys.exit("usage: rfc8439.py rfc8439.txt [poly1305]")
