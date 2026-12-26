#!/usr/bin/env python3
"""Make the test certificates of Rose.X509's tests (#1861) with openssl.

    python3 make_certs.py CHAIN ROOTS OUT

CHAIN is rose-os.org's chain in PEM, as openssl s_client -showcerts gives
it; ROOTS is a bundle of roots in PEM that holds ISRG Root X1 and X2,
such as Fedora's /etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem. OUT
is the directory to write the certificates to, one PEM file each:

    rose-leaf, ye2, root-ye, isrg-x2-cross   rose-os.org's chain, in order
    isrg-x1, isrg-x2                         the two roots, self-signed
    rsa-ca                                   RSA 2048, a CA, path length 1
    rsa-leaf                                 RSA 3072, signed by rsa-ca
                                             with PKCS #1 v1.5 and SHA-512
    pss-leaf                                 RSA 2048, signed by rsa-ca
                                             with PSS and SHA-256
    ec-ca                                    P-384, a CA, ECDSA SHA-384
    ec-leaf                                  P-256, signed by ec-ca with
                                             ECDSA SHA-256: host names, an
                                             IP address, and an unknown
                                             critical extension
    v1                                       a version 1 certificate,
                                             self-signed with ECDSA SHA-256
    ed                                       Ed25519, which Rose.X509 knows
                                             neither as a key nor as a
                                             signature algorithm

The keys are new each time, so the certificates are too: they are made
once and kept, and x509_vectors.py reads them.
"""

import os
import re
import subprocess
import sys
import tempfile


def der_length(n):
    if n < 0x80:
        return bytes([n])
    body = n.to_bytes((n.bit_length() + 7) // 8, "big")
    return bytes([0x80 | len(body)]) + body


def der_split(data):
    """The elements of DER data, each as (tag, whole element)."""
    out = []
    i = 0
    while i < len(data):
        tag = data[i]
        n = data[i + 1]
        j = i + 2
        if n & 0x80:
            count = n & 0x7F
            n = int.from_bytes(data[j:j + count], "big")
            j += count
        out.append((tag, data[i:j + n]))
        i = j + n
    return out


def der_contents(element):
    n = element[1]
    j = 2 + (n & 0x7F if n & 0x80 else 0)
    return element[j:]


def run(*args, data=None):
    return subprocess.run(args, input=data, check=True,
                          capture_output=True).stdout


def blocks(text):
    return re.findall(r"-----BEGIN CERTIFICATE-----.*?"
                      r"-----END CERTIFICATE-----\n?", text, re.S)


def find_root(bundle, name):
    for block in blocks(bundle):
        subject = run("openssl", "x509", "-noout", "-subject",
                      data=block.encode()).decode()
        if subject.strip().endswith("CN=" + name) \
                or subject.strip().endswith("CN = " + name):
            return block
    raise SystemExit("no " + name + " in the roots")


def main():
    chain_file, roots_file, out = sys.argv[1:4]
    os.makedirs(out, exist_ok=True)

    def write(name, pem):
        with open(os.path.join(out, name + ".pem"), "w",
                  newline="\n") as f:
            f.write(pem if pem.endswith("\n") else pem + "\n")

    with open(chain_file) as f:
        chain = blocks(f.read())
    if len(chain) != 4:
        raise SystemExit("expected four certificates in " + chain_file)
    for name, block in zip(["rose-leaf", "ye2", "root-ye", "isrg-x2-cross"],
                           chain):
        write(name, block)

    with open(roots_file) as f:
        roots = f.read()
    write("isrg-x1", find_root(roots, "ISRG Root X1"))
    write("isrg-x2", find_root(roots, "ISRG Root X2"))

    with tempfile.TemporaryDirectory() as tmp:
        def path(name):
            return os.path.join(tmp, name)

        def config(name, text):
            with open(path(name), "w") as f:
                f.write(text)
            return path(name)

        def key(name, *args):
            run("openssl", "genpkey", "-out", path(name + ".key"), *args)

        def csr(name, subject):
            run("openssl", "req", "-new", "-key", path(name + ".key"),
                "-subj", subject, "-out", path(name + ".csr"))

        def sign(name, issuer, extensions, *options):
            args = ["openssl", "x509", "-req", "-in", path(name + ".csr"),
                    "-days", "3650", "-out", path(name + ".pem")]
            if issuer == name:
                args += ["-key", path(name + ".key")]
            else:
                args += ["-CA", path(issuer + ".pem"),
                         "-CAkey", path(issuer + ".key")]
            if extensions:
                args += ["-extfile", config(name + ".ext", extensions)]
            run(*args, *options)
            with open(path(name + ".pem")) as f:
                write(name, f.read())

        ca_extensions = ("basicConstraints = critical, CA:TRUE, pathlen:1\n"
                         "keyUsage = critical, keyCertSign, cRLSign\n"
                         "subjectKeyIdentifier = hash\n")

        key("rsa-ca", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048")
        csr("rsa-ca", "/O=Rose tests/CN=RSA test CA")
        sign("rsa-ca", "rsa-ca", ca_extensions, "-sha256")

        leaf_extensions = ("basicConstraints = critical, CA:FALSE\n"
                           "keyUsage = critical, digitalSignature,"
                           " keyEncipherment\n"
                           "extendedKeyUsage = serverAuth\n"
                           "subjectAltName = DNS:rsa.example.org\n"
                           "subjectKeyIdentifier = hash\n"
                           "authorityKeyIdentifier = keyid\n")

        key("rsa-leaf", "-algorithm", "RSA",
            "-pkeyopt", "rsa_keygen_bits:3072")
        csr("rsa-leaf", "/CN=rsa.example.org")
        sign("rsa-leaf", "rsa-ca", leaf_extensions, "-sha512")

        key("pss-leaf", "-algorithm", "RSA",
            "-pkeyopt", "rsa_keygen_bits:2048")
        csr("pss-leaf", "/CN=pss.example.org")
        sign("pss-leaf", "rsa-ca",
             leaf_extensions.replace("rsa.example", "pss.example"),
             "-sha256", "-sigopt", "rsa_padding_mode:pss",
             "-sigopt", "rsa_pss_saltlen:digest",
             "-sigopt", "rsa_mgf1_md:sha256")

        key("ec-ca", "-algorithm", "EC", "-pkeyopt", "ec_paramgen_curve:P-384")
        csr("ec-ca", "/O=Rose tests/CN=EC test CA")
        sign("ec-ca", "ec-ca", ca_extensions.replace("pathlen:1", "pathlen:0"),
             "-sha384")

        key("ec-leaf", "-algorithm", "EC",
            "-pkeyopt", "ec_paramgen_curve:P-256")
        csr("ec-leaf", "/CN=ec.example.org")
        sign("ec-leaf", "ec-ca",
             "basicConstraints = CA:FALSE\n"
             "keyUsage = critical, digitalSignature\n"
             "extendedKeyUsage = serverAuth, clientAuth\n"
             "subjectAltName = DNS:ec.example.org, DNS:*.ec.example.org,"
             " IP:192.0.2.7, IP:2001:db8::7, email:test@example.org\n"
             "authorityKeyIdentifier = keyid\n"
             "1.3.6.1.4.1.32473.1 = critical, DER:05:00\n",
             "-sha256")

        key("ed", "-algorithm", "ED25519")
        csr("ed", "/CN=ed.example.org")
        sign("ed", "ed", "subjectAltName = DNS:ed.example.org\n")

        #  openssl makes only version 3 certificates now, with key
        #  identifiers even when asked for no extensions, so drop the
        #  version and the extensions from what it signs, and sign that
        #  again.

        key("v1", "-algorithm", "EC", "-pkeyopt", "ec_paramgen_curve:P-256")
        csr("v1", "/CN=version one")
        sign("v1", "v1", None, "-sha256")
        der = run("openssl", "x509", "-in", path("v1.pem"),
                  "-outform", "DER")
        tbs, algorithm, _ = der_split(der_contents(der))
        fields = der_split(der_contents(tbs[1]))
        if fields[0][0] != 0xA0:
            raise SystemExit("expected a version in the v1 certificate")
        body = b"".join(element for tag, element in fields[1:]
                        if tag != 0xA3)
        tbs = b"\x30" + der_length(len(body)) + body
        with open(path("v1.tbs"), "wb") as f:
            f.write(tbs)
        signature = run("openssl", "dgst", "-sha256", "-sign",
                        path("v1.key"), path("v1.tbs"))
        signature = b"\x00" + signature
        body = (tbs + algorithm[1] + b"\x03" + der_length(len(signature))
                + signature)
        der = b"\x30" + der_length(len(body)) + body
        write("v1", run("openssl", "x509", "-inform", "DER",
                        data=der).decode())


if __name__ == "__main__":
    main()
