#!/usr/bin/env python3
"""Write the vectors of Rose.X509's tests (#1861) from certificates.

    python3 x509_vectors.py CERTS OUT

CERTS is the directory that make_certs.py wrote. OUT is the directory to
write two files to:

x509.txt, read by x509_test, which holds

- for each certificate, its bytes and the fields that Rose.X509.Decode
  should find in it, all of them taken from openssl's own reading of the
  certificate (x509 -text, asn1parse and pkey), not from a parser of this
  script's:

      cert NAME
      der HEX
      version N
      serial HEX                  the integer's bytes, as DER has them
      algorithm NAME              Rose.X509.Signature_Algorithm
      tbs HEX                     what the signature signs
      signature HEX
      issuer HEX                  the whole name
      subject HEX
      not_before SECONDS          since 1970
      not_after SECONDS
      key KIND                    Rose.X509.Key_Kind
      modulus HEX                 for RSA
      exponent HEX
      point HEX                   for EC
      basic CA PATH | basic -     CA 1 or 0; PATH a number or -
      key_usage BITS | key_usage -    nine 0s and 1s, in RFC 5280's order
      eku SERVER ANY | eku -
      alt dns NAME | alt ip HEX | alt other    in the certificate's order
      ski HEX | ski -
      aki HEX | aki -
      unknown_critical 0 | 1
      unsupported_constraint 0 | 1    name or policy constraints
      end

- the certificates that sign others, each child with its issuer:

      verify CHILD ISSUER

- certificates made wrong on purpose, from the good ones, each with the
  Rose.X509.Status that Decode should give:

      bad STATUS WHAT HEX

bundle.pem: every certificate in PEM, in the same order, with comment
lines between them, as a root bundle has, and line ends of both kinds.
"""

import calendar
import copy
import ipaddress
import os
import re
import subprocess
import sys
import time

ORDER = ["rose-leaf", "ye2", "root-ye", "isrg-x2-cross", "isrg-x1",
         "isrg-x2", "rsa-ca", "rsa-leaf", "pss-leaf", "ec-ca", "ec-leaf",
         "v1", "ed"]

VERIFY = [("rose-leaf", "ye2"), ("ye2", "root-ye"), ("root-ye", "isrg-x2"),
          ("isrg-x2-cross", "isrg-x1"), ("isrg-x1", "isrg-x1"),
          ("isrg-x2", "isrg-x2"), ("rsa-ca", "rsa-ca"),
          ("rsa-leaf", "rsa-ca"), ("pss-leaf", "rsa-ca"),
          ("ec-ca", "ec-ca"), ("ec-leaf", "ec-ca"), ("v1", "v1")]

KEY_USAGES = ["Digital Signature", "Non Repudiation", "Key Encipherment",
              "Data Encipherment", "Key Agreement", "Certificate Sign",
              "CRL Sign", "Encipher Only", "Decipher Only"]

KNOWN_EXTENSIONS = ["X509v3 Basic Constraints", "X509v3 Key Usage",
                    "X509v3 Extended Key Usage",
                    "X509v3 Subject Alternative Name",
                    "X509v3 Subject Key Identifier",
                    "X509v3 Authority Key Identifier"]

#  Rose.X509 knows these, but Rose.X509.Paths refuses a chain with them.

CONSTRAINT_EXTENSIONS = ["X509v3 Name Constraints",
                         "X509v3 Policy Constraints",
                         "X509v3 Policy Mappings",
                         "X509v3 Inhibit Any Policy"]


def run(*args, data=None):
    return subprocess.run(args, input=data, check=True,
                          capture_output=True).stdout


def colon_hex(text):
    return bytes.fromhex(re.sub(r"[^0-9A-Fa-f]", "", text))


def integer_bytes(value):
    """A non-negative integer's bytes, as a DER INTEGER holds them."""
    return value.to_bytes(value.bit_length() // 8 + 1, "big")


def seconds(text):
    return calendar.timegm(time.strptime(text, "%b %d %H:%M:%S %Y GMT"))


def asn1_elements(der):
    """openssl asn1parse's elements: (offset, depth, header, length)."""
    out = []
    for line in run("openssl", "asn1parse", "-inform", "DER",
                    data=der).decode().splitlines():
        m = re.match(r"\s*(\d+):d=(\d+)\s+hl=(\d+)\s+l=\s*(\d+)", line)
        if m:
            out.append(tuple(int(x) for x in m.groups()) + (line,))
    return out


def extension_values(pem):
    """Each extension in x509 -text: name, critical, value lines."""
    text = run("openssl", "x509", "-noout", "-text",
               data=pem.encode()).decode()
    lines = text.splitlines()
    out = []
    inside = False
    for i, line in enumerate(lines):
        if line.strip() == "X509v3 extensions:":
            inside = True
            continue
        if not inside:
            continue
        if not line.startswith(" " * 12) or line.startswith(" " * 16):
            if not line.startswith(" " * 16):
                inside = False
            continue
        m = re.match(r"\s+(.+?):( critical)?\s*$", line)
        if m:
            value = []
            for later in lines[i + 1:]:
                if not later.startswith(" " * 16):
                    break
                value.append(later.strip())
            out.append((m.group(1), bool(m.group(2)), value))
    return out


def describe(name, pem):
    der = run("openssl", "x509", "-outform", "DER", data=pem.encode())
    text = run("openssl", "x509", "-noout", "-text",
               data=pem.encode()).decode()
    out = ["cert " + name, "der " + der.hex()]

    out.append("version " + re.search(r"Version: (\d)", text).group(1))
    serial = int(run("openssl", "x509", "-noout", "-serial",
                     data=pem.encode()).decode().split("=")[1], 16)
    out.append("serial " + integer_bytes(serial).hex())

    algorithm = re.search(r"Signature Algorithm: (\S+)", text).group(1)
    if algorithm == "rsassaPss":
        hash_name = re.search(r"Hash Algorithm: (\w+)", text).group(1)
        salt = int(re.search(r"Salt Length: 0x([0-9A-Fa-f]+)", text)
                   .group(1), 16)
        digest = {"sha256": 32, "sha384": 48, "sha512": 64}.get(hash_name)
        algorithm = ("RSA_PSS_" + hash_name.upper()
                     if digest == salt else "Unknown")
    else:
        algorithm = {"sha256WithRSAEncryption": "RSA_PKCS1_SHA256",
                     "sha384WithRSAEncryption": "RSA_PKCS1_SHA384",
                     "sha512WithRSAEncryption": "RSA_PKCS1_SHA512",
                     "ecdsa-with-SHA256": "ECDSA_SHA256",
                     "ecdsa-with-SHA384": "ECDSA_SHA384"}.get(algorithm,
                                                             "Unknown")
    out.append("algorithm " + algorithm)

    elements = asn1_elements(der)
    top = [e for e in elements if e[1] == 1]
    tbs, _, signature = top
    out.append("tbs " + der[tbs[0]:tbs[0] + tbs[2] + tbs[3]].hex())
    out.append("signature "
               + der[signature[0] + signature[2] + 1:
                     signature[0] + signature[2] + signature[3]].hex())

    fields = [e for e in elements
              if e[1] == 2 and tbs[0] < e[0] < tbs[0] + tbs[2] + tbs[3]]
    if "cont [ 0 ]" in fields[0][4]:
        fields = fields[1:]
    for label, field in (("issuer", fields[2]), ("subject", fields[4])):
        out.append(label + " "
                   + der[field[0]:field[0] + field[2] + field[3]].hex())

    for label, option in (("not_before", "-startdate"),
                          ("not_after", "-enddate")):
        value = run("openssl", "x509", "-noout", option,
                    data=pem.encode()).decode().split("=")[1].strip()
        out.append(label + " " + str(seconds(value)))

    key = run("openssl", "pkey", "-pubin", "-noout", "-text",
              data=run("openssl", "x509", "-noout", "-pubkey",
                       data=pem.encode())).decode()
    if key.startswith("Public-Key:") and "Modulus:" in key:
        #  Some versions of openssl print the modulus with the zero byte
        #  that DER puts before a first byte with its top bit set, and
        #  some without.
        modulus = colon_hex(re.search(r"Modulus:\n((?:\s+[0-9a-f:]+\n)+)",
                                      key).group(1))
        modulus = integer_bytes(int.from_bytes(modulus, "big"))
        exponent = int(re.search(r"Exponent: (\d+)", key).group(1))
        out += ["key RSA", "modulus " + modulus.hex(),
                "exponent " + integer_bytes(exponent).hex()]
    elif "ASN1 OID: prime256v1" in key or "ASN1 OID: secp384r1" in key:
        point = colon_hex(re.search(r"pub:\n((?:\s+[0-9a-f:]+\n)+)",
                                    key).group(1))
        kind = "EC_P256" if "prime256v1" in key else "EC_P384"
        out += ["key " + kind, "point " + point.hex()]
    else:
        out.append("key Unknown")

    extensions = {n: (c, v) for n, c, v in extension_values(pem)}

    if "X509v3 Basic Constraints" in extensions:
        value = extensions["X509v3 Basic Constraints"][1][0]
        ca = "1" if "CA:TRUE" in value else "0"
        m = re.search(r"pathlen:(\d+)", value)
        out.append("basic " + ca + " " + (m.group(1) if m else "-"))
    else:
        out.append("basic -")

    if "X509v3 Key Usage" in extensions:
        names = [n.strip() for n in
                 extensions["X509v3 Key Usage"][1][0].split(",")]
        out.append("key_usage " + "".join("1" if u in names else "0"
                                          for u in KEY_USAGES))
    else:
        out.append("key_usage -")

    if "X509v3 Extended Key Usage" in extensions:
        names = [n.strip() for n in
                 extensions["X509v3 Extended Key Usage"][1][0].split(",")]
        out.append("eku "
                   + ("1" if "TLS Web Server Authentication" in names
                      else "0") + " "
                   + ("1" if "Any Extended Key Usage" in names else "0"))
    else:
        out.append("eku -")

    if "X509v3 Subject Alternative Name" in extensions:
        for item in " ".join(extensions["X509v3 Subject Alternative Name"]
                             [1]).split(", "):
            if item.startswith("DNS:"):
                out.append("alt dns " + item[4:])
            elif item.startswith("IP Address:"):
                address = ipaddress.ip_address(item[11:])
                out.append("alt ip " + address.packed.hex())
            else:
                out.append("alt other")

    for label, name in (("ski", "X509v3 Subject Key Identifier"),
                        ("aki", "X509v3 Authority Key Identifier")):
        if name in extensions:
            value = extensions[name][1][0]
            if value.startswith("keyid:"):
                value = value[6:]
            out.append(label + " " + colon_hex(value).hex())
        else:
            out.append(label + " -")

    unknown = any(c and n not in KNOWN_EXTENSIONS + CONSTRAINT_EXTENSIONS
                  for n, (c, _) in extensions.items())
    out.append("unknown_critical " + ("1" if unknown else "0"))
    constraint = any(n in CONSTRAINT_EXTENSIONS for n in extensions)
    out.append("unsupported_constraint " + ("1" if constraint else "0"))
    out.append("end")
    return der, out


#  A small DER tree, to make certificates wrong in one place and encode
#  the rest again as it was.

class Node:
    def __init__(self, tag, value=None, kids=None):
        self.tag = tag          # the tag's bytes
        self.value = value      # contents, if primitive
        self.kids = kids        # elements, if constructed or wrapped
        self.prefix = b""       # bytes before wrapped kids
        self.header = None      # a header to use in place of DER's
        self.trailer = b""      # bytes after the contents

    def contents(self):
        if self.kids is None:
            return self.value
        return self.prefix + b"".join(k.encode() for k in self.kids)

    def encode(self):
        body = self.contents()
        header = (self.header(len(body)) if self.header
                  else self.tag + length(len(body)))
        return header + body + self.trailer


def length(n):
    if n < 0x80:
        return bytes([n])
    body = n.to_bytes((n.bit_length() + 7) // 8, "big")
    return bytes([0x80 | len(body)]) + body


def parse(data):
    out = []
    i = 0
    while i < len(data):
        tag = data[i:i + 1]
        n = data[i + 1]
        j = i + 2
        if n & 0x80:
            count = n & 0x7F
            n = int.from_bytes(data[j:j + count], "big")
            j += count
        body = data[j:j + n]
        if tag[0] & 0x20:
            out.append(Node(tag, kids=parse(body)))
        else:
            out.append(Node(tag, value=body))
        i = j + n
    return out


def wrap(node, skip=0):
    """Read the contents of a primitive node as elements."""
    node.prefix = node.value[:skip]
    node.kids = parse(node.value[skip:])
    return node


def tree(der):
    root = parse(der)[0]
    if root.encode() != der:
        raise SystemExit("the DER tree doesn't encode as it read")
    return root


def oid(text):
    parts = [int(p) for p in text.split(".")]
    out = bytes([parts[0] * 40 + parts[1]])
    for part in parts[2:]:
        chunk = [part & 0x7F]
        part >>= 7
        while part:
            chunk.insert(0, 0x80 | (part & 0x7F))
            part >>= 7
        out += bytes(chunk)
    return out


def tbs_fields(cert):
    """The tbsCertificate's fields, the version first if it has one."""
    return cert.kids[0].kids


def extension(cert, dotted):
    for item in tbs_fields(cert)[-1].kids[0].kids:
        if item.kids[0].value == oid(dotted):
            return item
    raise SystemExit("no extension " + dotted)


def extension_value(cert, dotted):
    item = extension(cert, dotted)
    return wrap(item.kids[-1]).kids[0]


SUBJECT_ALT_NAME = "2.5.29.17"
KEY_USAGE = "2.5.29.15"
BASIC_CONSTRAINTS = "2.5.29.19"
EXTENDED_KEY_USAGE = "2.5.29.37"


def bad_cases(certs):
    """(status, what, der) for each certificate made wrong on purpose."""
    cases = []

    def case(status, what, base, change):
        cert = tree(certs[base])
        result = change(cert)
        der = result if isinstance(result, bytes) else cert.encode()
        cases.append((status, what, der))

    def header(*octets):
        return lambda n: bytes(octets) + n.to_bytes(2, "big")

    leaf = "ec-leaf"

    case("Truncated", "last-byte-missing", leaf,
         lambda c: c.encode()[:-1])
    case("Trailing_Data", "byte-after-certificate", leaf,
         lambda c: c.encode() + b"\x00")

    def indefinite(c):
        c.header = lambda n: b"\x30\x80"
        c.trailer = b"\x00\x00"
    case("Not_DER", "indefinite-length", leaf, indefinite)

    def leading_zero(c):
        c.header = header(0x30, 0x83, 0x00)
    case("Not_DER", "length-with-leading-zero", leaf, leading_zero)

    def five_bytes(c):
        c.header = header(0x30, 0x85, 0x00, 0x00, 0x00)
    case("Unsupported_Encoding", "five-byte-length", leaf, five_bytes)

    def long_short(c):
        serial = tbs_fields(c)[1]
        serial.header = lambda n: b"\x02\x81" + bytes([n])
    case("Not_DER", "long-form-for-short-length", leaf, long_short)

    def long_tag(c):
        serial = tbs_fields(c)[1]
        serial.header = lambda n: b"\x1F\x02" + length(n)
    case("Not_DER", "long-form-for-small-tag", leaf, long_tag)

    def past_parent(c):
        not_after = tbs_fields(c)[4].kids[1]
        not_after.header = lambda n: not_after.tag + length(n + 1)
    case("Truncated", "element-past-its-parent", leaf, past_parent)

    def serial_zero(c):
        tbs_fields(c)[1].value = b"\x00\x12\x34"
    case("Not_DER", "serial-with-leading-zero", leaf, serial_zero)

    def serial_long(c):
        tbs_fields(c)[1].value = b"\x01" * 21
    case("Bad_Serial", "serial-of-21-bytes", leaf, serial_long)

    def version_default(c):
        tbs_fields(c)[0].kids[0].value = b"\x00"
    case("Not_DER", "version-1-written-out", leaf, version_default)

    def version_four(c):
        tbs_fields(c)[0].kids[0].value = b"\x03"
    case("Bad_Version", "version-4", leaf, version_four)

    def no_version(c):
        del tbs_fields(c)[0]
    case("Bad_Version", "version-1-with-extensions", leaf, no_version)

    def unique_id(c):
        tbs_fields(c).append(Node(b"\x81", value=b"\x00\x01"))
    case("Bad_Version", "version-1-with-unique-id", "v1", unique_id)

    def empty_extensions(c):
        tbs_fields(c)[-1].kids[0].kids = []
    case("Bad_Extension", "no-extensions-in-list", leaf, empty_extensions)

    def critical_false(c):
        item = extension(c, EXTENDED_KEY_USAGE)
        item.kids.insert(1, Node(b"\x01", value=b"\x00"))
    case("Not_DER", "critical-false-written-out", leaf, critical_false)

    def critical_one(c):
        item = extension(c, KEY_USAGE)
        item.kids[1].value = b"\x01"
    case("Not_DER", "critical-not-ff", leaf, critical_one)

    def duplicate(c):
        items = tbs_fields(c)[-1].kids[0].kids
        items.append(copy.deepcopy(extension(c, SUBJECT_ALT_NAME)))
    case("Duplicate_Extension", "subject-alt-name-twice", leaf, duplicate)

    def mismatch(c):
        c.kids[1].kids[0].value = oid("1.2.840.10045.4.3.3")
    case("Algorithm_Mismatch", "outer-algorithm-differs", leaf, mismatch)

    def ecdsa_null(c):
        for algorithm in (c.kids[1], tbs_fields(c)[2]):
            algorithm.kids.append(Node(b"\x05", value=b""))
    case("Bad_Algorithm", "ecdsa-with-null-parameters", leaf, ecdsa_null)

    def pss_trailer(c):
        for algorithm in (c.kids[1], tbs_fields(c)[2]):
            algorithm.kids[1].kids.append(
                Node(b"\xA3", kids=[Node(b"\x02", value=b"\x01")]))
    case("Not_DER", "pss-trailer-written-out", "pss-leaf", pss_trailer)

    def not_after(text):
        def change(c):
            field = tbs_fields(c)[4].kids[1]
            field.tag = b"\x17" if len(text) == 13 or len(text) == 11 \
                else b"\x18"
            field.value = text.encode()
        return change
    case("Bad_Time", "month-13", leaf, not_after("361323091956Z"))
    case("Bad_Time", "no-seconds", leaf, not_after("3612230919Z"))
    case("Bad_Time", "fraction-of-a-second", leaf,
         not_after("20361223091956.5Z"))
    case("Bad_Time", "29-february-2027", leaf, not_after("270229000000Z"))
    case("Bad_Time", "local-time", leaf, not_after("361223091956+0100"))

    def empty_rdn(c):
        tbs_fields(c)[3].kids.append(Node(b"\x31", kids=[]))
    case("Bad_Name", "empty-set-in-issuer", leaf, empty_rdn)

    def short_point(c):
        key = tbs_fields(c)[6].kids[1]
        key.value = key.value[:-1]
    case("Bad_Key", "point-one-byte-short", leaf, short_point)

    def compressed(c):
        key = tbs_fields(c)[6].kids[1]
        key.value = b"\x00\x02" + key.value[2:34]
    case("Bad_Key", "compressed-point", leaf, compressed)

    def negative_modulus(c):
        key = wrap(tbs_fields(c)[6].kids[1], 1)
        modulus = key.kids[0].kids[0]
        modulus.value = modulus.value[1:]
    case("Bad_Key", "modulus-without-its-zero", "rsa-leaf", negative_modulus)

    def unused_eight(c):
        c.kids[2].value = b"\x08" + c.kids[2].value[1:]
    case("Not_DER", "signature-with-8-unused-bits", leaf, unused_eight)

    def unused_one(c):
        value = bytearray(c.kids[2].value)
        value[0] = 1
        value[-1] &= 0xFE
        c.kids[2].value = bytes(value)
    case("Bad_Signature", "signature-with-1-unused-bit", leaf, unused_one)

    def not_bit_string(c):
        c.kids[2].tag = b"\x04"
    case("Bad_Structure", "signature-not-a-bit-string", leaf,
         not_bit_string)

    def trailing_zero(c):
        usage = extension_value(c, KEY_USAGE)
        usage.value = bytes([usage.value[0] - 1]) + usage.value[1:]
    case("Not_DER", "key-usage-with-trailing-zero", leaf, trailing_zero)

    def not_ascii(c):
        names = extension_value(c, SUBJECT_ALT_NAME)
        names.kids[0].value = b"\xC3" + names.kids[0].value[1:]
    case("Bad_Extension", "host-name-not-ascii", leaf, not_ascii)

    def five_byte_ip(c):
        names = extension_value(c, SUBJECT_ALT_NAME)
        for name in names.kids:
            if name.tag == b"\x87":
                name.value += b"\x00"
                break
    case("Bad_Extension", "ip-address-of-5-bytes", leaf, five_byte_ip)

    def no_names(c):
        extension_value(c, SUBJECT_ALT_NAME).kids = []
    case("Bad_Extension", "no-alt-names", leaf, no_names)

    def ca_false(c):
        extension_value(c, BASIC_CONSTRAINTS).kids.insert(
            0, Node(b"\x01", value=b"\x00"))
    case("Not_DER", "ca-false-written-out", leaf, ca_false)

    def negative_path(c):
        extension_value(c, BASIC_CONSTRAINTS).kids[1].value = b"\xFF"
    case("Bad_Extension", "negative-path-length", "ec-ca", negative_path)

    return cases


def main():
    certs_dir, out = sys.argv[1:3]
    lines = []
    ders = {}
    pems = {}
    for name in ORDER:
        with open(os.path.join(certs_dir, name + ".pem")) as f:
            pems[name] = f.read()
        der, described = describe(name, pems[name])
        ders[name] = der
        lines += described
    for child, issuer in VERIFY:
        lines.append("verify " + child + " " + issuer)
    for status, what, der in bad_cases(ders):
        lines.append("bad " + status + " " + what + " " + der.hex())

    with open(os.path.join(out, "x509.txt"), "w", newline="\n") as f:
        f.write("\n".join(lines) + "\n")

    with open(os.path.join(out, "bundle.pem"), "w", newline="") as f:
        for index, name in enumerate(ORDER):
            end = "\r\n" if index % 2 else "\n"
            f.write("# " + name + end)
            f.write(pems[name].replace("\n", end))
            f.write(end)


if __name__ == "__main__":
    main()
