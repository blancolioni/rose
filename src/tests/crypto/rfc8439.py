"""Convert RFC 8439's ChaCha20 test vectors into the lines that
crypto_test reads (#1871).

    python3 rfc8439.py rfc8439.txt > vectors/chacha20.txt

Each line is

    chacha20 NAME KEY NONCE COUNTER PLAINTEXT CIPHERTEXT

with the bytes in hex. A vector of the block function (sections 2.3.2
and A.1) has 64 zero bytes of plaintext, so that its ciphertext is the
serialized block.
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


main()
