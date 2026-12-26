#!/usr/bin/env python3
"""Record sessions of tls_live with openssl s_server (#1864).

    python3 record.py WORK

makes a test CA, an intermediate and server certificates for
server.test in the directory WORK, writes the CA to vectors/test-ca.pem,
and records a session of obj/tls_live against openssl s_server for each
of SESSIONS into vectors/session-NAME.txt, which client_tests replays.
The client's random values come from the session's name, so recording
again changes only what the server chose. Run it from src/tests/tls after
gprbuild -P tls_test.gpr; see vectors/README.
"""

import hashlib
import os
import shutil
import subprocess
import sys
import time

HOST = "server.test"

SESSIONS = [
    # name, certificate, s_server arguments, stdin script
    ("p256-chacha", "p256",
     ["-ciphersuites", "TLS_CHACHA20_POLY1305_SHA256", "-www"], None),
    ("p256-aes128", "p256",
     ["-ciphersuites", "TLS_AES_128_GCM_SHA256", "-www"], None),
    ("p384-aes256", "p384",
     ["-ciphersuites", "TLS_AES_256_GCM_SHA384", "-www"], None),
    ("rsa-pss256", "rsa",
     ["-sigalgs", "rsa_pss_rsae_sha256", "-www"], None),
    ("rsa-pss384", "rsa",
     ["-sigalgs", "rsa_pss_rsae_sha384", "-www"], None),
    ("rsa-pss512", "rsa",
     ["-sigalgs", "rsa_pss_rsae_sha512", "-www"], None),
    # -stateless sends a HelloRetryRequest only without -www.
    ("retry", "p256", ["-stateless"],
     [(1.0, b"hello\n"), (0.5, b"Q\n")]),
    ("request", "p256", ["-verify", "1", "-www"], None),
    ("key-update", "p256", [],
     [(1.0, b"hello\n"), (0.5, b"K\n"), (0.5, b"after\n"), (0.5, b"Q\n")]),
]


def run(*args, **kw):
    subprocess.run(args, check=True, stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL, **kw)


def certificates(work):
    """The CA, an intermediate, and leaves for HOST in WORK."""
    def key(name, kind):
        path = os.path.join(work, name + ".key")
        if kind == "rsa":
            run("openssl", "genpkey", "-algorithm", "RSA",
                "-pkeyopt", "rsa_keygen_bits:2048", "-out", path)
        else:
            run("openssl", "genpkey", "-algorithm", "EC",
                "-pkeyopt", "ec_paramgen_curve:" + kind, "-out", path)
        return path

    def ext(name, text):
        path = os.path.join(work, name + ".ext")
        with open(path, "w", newline="\n") as f:
            f.write(text)
        return path

    leaf_ext = ext("leaf", "basicConstraints=critical,CA:false\n"
                   "keyUsage=critical,digitalSignature\n"
                   "extendedKeyUsage=serverAuth\n"
                   "subjectAltName=DNS:" + HOST + "\n"
                   "subjectKeyIdentifier=hash\n"
                   "authorityKeyIdentifier=keyid\n")
    inter_ext = ext("inter", "basicConstraints=critical,CA:true,pathlen:0\n"
                    "keyUsage=critical,keyCertSign\n"
                    "subjectKeyIdentifier=hash\n"
                    "authorityKeyIdentifier=keyid\n")

    ca_key = key("ca", "P-256")
    ca = os.path.join(work, "ca.pem")
    run("openssl", "req", "-x509", "-new", "-key", ca_key, "-out", ca,
        "-days", "7300", "-subj", "/CN=Rose TLS test CA",
        "-sha256", "-extensions", "v3_ca", "-addext",
        "keyUsage=critical,keyCertSign,cRLSign")

    def sign(name, kind, issuer, issuer_key, extensions, subject):
        k = key(name, kind)
        csr = os.path.join(work, name + ".csr")
        pem = os.path.join(work, name + ".pem")
        run("openssl", "req", "-new", "-key", k, "-out", csr,
            "-subj", subject)
        run("openssl", "x509", "-req", "-in", csr, "-CA", issuer,
            "-CAkey", issuer_key, "-CAcreateserial", "-out", pem,
            "-days", "3650", "-sha256", "-extfile", extensions)
        return pem, k

    inter, inter_key = sign("inter", "P-384", ca, ca_key, inter_ext,
                            "/CN=Rose TLS test intermediate")
    leaves = {
        "p256": sign("p256", "P-256", ca, ca_key, leaf_ext, "/CN=" + HOST),
        "p384": sign("p384", "P-384", ca, ca_key, leaf_ext, "/CN=" + HOST),
        "rsa": sign("rsa", "rsa", inter, inter_key, leaf_ext, "/CN=" + HOST),
    }
    return ca, inter, leaves


def record(name, cert, key, chain, extra, script, port):
    seed = hashlib.sha256(b"rose tls " + name.encode()).digest()
    random = hashlib.sha256(seed + b"random").hexdigest()
    private = hashlib.sha256(seed + b"private").hexdigest()
    args = ["openssl", "s_server", "-accept", str(port), "-naccept", "1",
            "-tls1_3", "-groups", "X25519", "-alpn", "http/1.1",
            "-cert", cert, "-key", key, "-ign_eof"] + extra
    if chain:
        args += ["-cert_chain", chain]
    server = subprocess.Popen(args, stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT)
    try:
        for line in server.stdout:
            if line.startswith(b"ACCEPT"):
                break
        client = subprocess.Popen(
            ["obj/tls_live", "127.0.0.1", str(port), "vectors/test-ca.pem",
             "-name", HOST, "-record", "vectors/session-%s.txt" % name,
             "-random", random, "-private", private])
        for delay, text in script or []:
            time.sleep(delay)
            server.stdin.write(text)
            server.stdin.flush()
        client.wait(timeout=30)
        print(name, "recorded" if client.returncode == 0 else "FAILED")
    finally:
        if server.poll() is None:
            server.kill()
        server.wait()


def main():
    work = sys.argv[1]
    os.makedirs(work, exist_ok=True)
    ca, inter, leaves = certificates(work)
    with open(ca) as f, open("vectors/test-ca.pem", "w", newline="\n") as o:
        o.write("Rose TLS test CA, made by record.py; see README.\n")
        o.write(f.read())
    port = 44330
    for name, which, extra, script in SESSIONS:
        cert, key = leaves[which]
        record(name, cert, key, inter if which == "rsa" else None,
               extra, script, port)
        port += 1
    shutil.rmtree(work)


if __name__ == "__main__":
    main()
