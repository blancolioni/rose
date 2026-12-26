#!/usr/bin/env python3
"""Make the certificates and cases of Rose.X509.Paths's tests (#1862).

    python3 make_paths.py OUT

writes a small PKI with fixed dates to OUT/paths, one PEM file per
certificate, and the cases to OUT/paths.txt. The keys are new each time,
so the certificates are made once and kept. Each case is one line:

    case NAME HOST NOW TRUSTED ANCHORS CHAIN REASON POSITION BY_ANCHOR

HOST is the host to match; NOW, seconds since 1970; TRUSTED, 1 or 0 for
whether the clock is; ANCHORS and CHAIN, certificate names separated by
commas, or - for none, each a file in OUT/paths or OUT/certs (the
certificates of x509.txt), the chain's first the server's, and a name
written truncated:NAME standing for that certificate cut short; REASON,
POSITION and BY_ANCHOR, the Rose.X509.Paths.Outcome that Validate should
give.

The PKI, all valid from 2020 to 2040 unless it says otherwise:

    root          P-384, the anchor of most cases
    int           RSA 2048, by root; the issuer of the leaves
    leaf          P-256, by int: www.example.org, *.app.example.org,
                  digitalSignature, serverAuth; valid in 2026
    int-*         int's subject and key, by root, each wrong one way
    leaf-*        by int, each wrong one way
    root-pl0      a second root, with a path length of 0
    int-pl0       by root-pl0, the issuer of leaf-pl0
    root-expired  a root that expired in 2025, the issuer of int-old,
                  which has int's subject and key
    deep-1 ...    a chain of eight intermediates under root, each by the
    deep-8        one before; leaf-deep6 is by deep-6, leaf-deep7 by
                  deep-7, leaf-deep8 by deep-8
    leaf-other-key  by impostor, a key with int's subject: no issuer
"""

import calendar
import os
import subprocess
import sys
import tempfile
import time

NOW = calendar.timegm(time.strptime("2026-06-01 12:00:00",
                                    "%Y-%m-%d %H:%M:%S"))

#  rose-os.org's chain, from x509.txt's certificates: the leaf is valid
#  from 1797083895 to 1804859894.

ROSE_NOW = calendar.timegm(time.strptime("2027-01-01 00:00:00",
                                         "%Y-%m-%d %H:%M:%S"))


def run(*args):
    return subprocess.run(args, check=True, capture_output=True).stdout


SPACES = str.maketrans({" ": "_", ",": None, ":": None})


def main():
    out = sys.argv[1]
    certs = os.path.join(out, "paths")
    os.makedirs(certs, exist_ok=True)

    with tempfile.TemporaryDirectory() as tmp:
        def path(name):
            return os.path.join(tmp, name)

        def key(name, kind):
            if kind == "rsa":
                options = ["-algorithm", "RSA",
                           "-pkeyopt", "rsa_keygen_bits:2048"]
            else:
                options = ["-algorithm", "EC",
                           "-pkeyopt", "ec_paramgen_curve:" + kind]
            run("openssl", "genpkey", "-out", path(name + ".key"), *options)

        def make(name, key_name, subject, issuer, extensions,
                 not_before="20200101000000Z", not_after="20400101000000Z",
                 digest="-sha256"):
            run("openssl", "req", "-new", "-key", path(key_name + ".key"),
                "-subj", subject, "-out", path(name + ".csr"))
            with open(path(name + ".ext"), "w") as f:
                f.write(extensions)
            args = ["openssl", "x509", "-req", "-in", path(name + ".csr"),
                    "-not_before", not_before, "-not_after", not_after,
                    "-extfile", path(name + ".ext"), digest,
                    "-out", path(name + ".pem")]
            if issuer is None:
                args += ["-key", path(key_name + ".key")]
            else:
                issuer_name, issuer_key = issuer
                args += ["-CA", path(issuer_name + ".pem"),
                         "-CAkey", path(issuer_key + ".key")]
            run(*args)
            with open(path(name + ".pem")) as f, \
                    open(os.path.join(certs, name + ".pem"), "w",
                         newline="\n") as g:
                g.write(f.read())

        ca = ("basicConstraints = critical, CA:TRUE\n"
              "keyUsage = critical, keyCertSign, cRLSign\n"
              "subjectKeyIdentifier = hash\n")
        issued_ca = ca + "authorityKeyIdentifier = keyid\n"
        server = ("basicConstraints = critical, CA:FALSE\n"
                  "keyUsage = critical, digitalSignature\n"
                  "extendedKeyUsage = serverAuth\n"
                  "subjectAltName = DNS:www.example.org,"
                  " DNS:*.app.example.org\n"
                  "subjectKeyIdentifier = hash\n"
                  "authorityKeyIdentifier = keyid\n")
        in_2026 = {"not_before": "20260101000000Z",
                   "not_after": "20270101000000Z"}
        int_subject = "/O=Rose tests/CN=Intermediate"

        key("root", "P-384")
        make("root", "root", "/O=Rose tests/CN=Root", None, ca,
             digest="-sha384")

        key("int", "rsa")
        make("int", "int", int_subject, ("root", "root"), issued_ca,
             digest="-sha384")

        key("leaf", "P-256")
        make("leaf", "leaf", "/CN=www.example.org", ("int", "int"), server,
             **in_2026)

        #  int's subject and key, each wrong one way.

        def bad_int(name, extensions, **dates):
            make(name, "int", int_subject, ("root", "root"), extensions,
                 digest="-sha384", **dates)

        bad_int("int-expired", issued_ca, not_after="20250101000000Z")
        bad_int("int-future", issued_ca, not_before="20270101000000Z")
        bad_int("int-not-ca", issued_ca.replace("CA:TRUE", "CA:FALSE"))
        bad_int("int-no-basic",
                issued_ca.replace("basicConstraints = critical, CA:TRUE\n",
                                  ""))
        bad_int("int-no-cert-sign",
                issued_ca.replace("keyCertSign, cRLSign",
                                  "digitalSignature"))
        bad_int("int-client-only",
                issued_ca + "extendedKeyUsage = clientAuth\n")
        bad_int("int-server-eku",
                issued_ca + "extendedKeyUsage = serverAuth\n")
        bad_int("int-unknown-critical",
                issued_ca + "1.3.6.1.4.1.32473.2 = critical, DER:05:00\n")
        bad_int("int-name-constraints",
                issued_ca + "nameConstraints = critical,"
                " permitted;DNS:example.org\n")
        bad_int("int-name-constraints-noncritical",
                issued_ca + "nameConstraints = permitted;DNS:example.org\n")
        bad_int("int-policy-constraints",
                issued_ca + "policyConstraints = requireExplicitPolicy:0\n")
        bad_int("int-policy-mappings",
                issued_ca + "policyMappings = 1.3.6.1.4.1.32473.1:"
                "1.3.6.1.4.1.32473.2\n")
        bad_int("int-inhibit-any-policy",
                issued_ca + "inhibitAnyPolicy = 0\n")

        #  Leaves by int, each wrong one way.

        def bad_leaf(name, extensions, subject="/CN=www.example.org",
                     issuer=("int", "int"), **dates):
            key(name, "P-256")
            dates = dates or in_2026
            make(name, name, subject, issuer, extensions, **dates)

        bad_leaf("leaf-expired", server, not_before="20250101000000Z",
                 not_after="20260301000000Z")
        bad_leaf("leaf-client-only",
                 server.replace("serverAuth", "clientAuth"))
        bad_leaf("leaf-key-encipherment",
                 server.replace("digitalSignature", "keyEncipherment"))
        bad_leaf("leaf-no-usages",
                 server.replace("keyUsage = critical, digitalSignature\n", "")
                 .replace("extendedKeyUsage = serverAuth\n", ""))
        bad_leaf("leaf-common-name-only",
                 server.replace("subjectAltName = DNS:www.example.org,"
                                " DNS:*.app.example.org\n", ""))
        bad_leaf("leaf-bad-wildcards",
                 server.replace("DNS:www.example.org, DNS:*.app.example.org",
                                "DNS:*.org, DNS:f*.example.org,"
                                " DNS:*.*.example.org"))
        bad_leaf("leaf-unknown-critical",
                 server + "1.3.6.1.4.1.32473.3 = critical, DER:05:00\n")

        #  A leaf whose issuer is named int, without key identifiers, but
        #  signed with another key.

        key("impostor", "rsa")
        make("impostor", "impostor", int_subject, ("root", "root"),
             issued_ca, digest="-sha384")
        bad_leaf("leaf-bad-signature",
                 server.replace("subjectKeyIdentifier = hash\n"
                                "authorityKeyIdentifier = keyid\n",
                                "subjectKeyIdentifier = none\n"
                                "authorityKeyIdentifier = none\n"),
                 issuer=("impostor", "impostor"))

        #  The same, but with the impostor's key identifier, so that int
        #  can't be its issuer.

        bad_leaf("leaf-other-key", server, issuer=("impostor", "impostor"))

        #  A root that allows no intermediate.

        key("root-pl0", "P-256")
        make("root-pl0", "root-pl0", "/O=Rose tests/CN=Root pathlen 0",
             None, ca.replace("CA:TRUE", "CA:TRUE, pathlen:0"))
        key("int-pl0", "P-256")
        make("int-pl0", "int-pl0", "/O=Rose tests/CN=Under pathlen 0",
             ("root-pl0", "root-pl0"), issued_ca)
        bad_leaf("leaf-pl0", server, issuer=("int-pl0", "int-pl0"))

        #  An expired root over int's key.

        key("root-expired", "P-256")
        make("root-expired", "root-expired", "/O=Rose tests/CN=Old root",
             None, ca, not_after="20250101000000Z")
        make("int-old", "int", int_subject, ("root-expired", "root-expired"),
             issued_ca)

        #  A chain of eight intermediates.

        previous = ("root", "root")
        for depth in range(1, 9):
            name = "deep-%d" % depth
            key(name, "P-256")
            make(name, name, "/O=Rose tests/CN=Deep %d" % depth, previous,
                 issued_ca)
            previous = (name, name)
        for depth in (6, 7, 8):
            bad_leaf("leaf-deep%d" % depth, server,
                     issuer=("deep-%d" % depth,) * 2)

    def deep(depth):
        return ",".join(["leaf-deep%d" % depth]
                        + ["deep-%d" % d for d in range(depth, 0, -1)])

    host = "www.example.org"
    cases = [
        #  name, host, now, trusted, anchors, chain, reason, position,
        #  by anchor
        ("valid", host, NOW, 1, "root", "leaf,int", "None", 0, 0),
        ("host in capitals with a dot", "WWW.Example.ORG.", NOW, 1, "root",
         "leaf,int", "None", 0, 0),
        ("wildcard", "a.app.example.org", NOW, 1, "root", "leaf,int",
         "None", 0, 0),
        ("wildcard needs a label", "app.example.org", NOW, 1, "root",
         "leaf,int", "Name_Mismatch", 1, 0),
        ("wildcard is one label", "a.b.app.example.org", NOW, 1, "root",
         "leaf,int", "Name_Mismatch", 1, 0),
        ("another host", "example.org", NOW, 1, "root", "leaf,int",
         "Name_Mismatch", 1, 0),
        ("an address", "192.0.2.1", NOW, 1, "root", "leaf,int",
         "Name_Mismatch", 1, 0),
        ("an empty host", "-", NOW, 1, "root", "leaf,int",
         "Name_Mismatch", 1, 0),
        ("root sent too", host, NOW, 1, "root", "leaf,int,root", "None",
         0, 0),
        ("unrelated certificate sent", host, NOW, 1, "root",
         "leaf,root-pl0,int", "None", 0, 0),
        ("anchors in a bundle", host, NOW, 1, "root-pl0,root-expired,root",
         "leaf,int", "None", 0, 0),
        ("intermediate as anchor", host, NOW, 1, "int", "leaf", "None", 0,
         0),
        ("server pinned", host, NOW, 1, "leaf", "leaf", "None", 0, 0),
        ("untrusted clock", host, NOW, 0, "root", "leaf,int",
         "Untrusted_Clock", 0, 0),
        ("no chain", host, NOW, 1, "root", "-", "Malformed", 0, 0),
        ("intermediate cut short", host, NOW, 1, "root",
         "leaf,truncated:int", "Malformed", 2, 0),
        ("no anchors", host, NOW, 1, "-", "leaf,int", "Unknown_Issuer", 2,
         0),
        ("other anchors", host, NOW, 1, "root-pl0", "leaf,int",
         "Unknown_Issuer", 2, 0),
        ("intermediate missing", host, NOW, 1, "root", "leaf",
         "Unknown_Issuer", 1, 0),
        ("leaf not yet valid", host, NOW - 200 * 86400, 1, "root",
         "leaf,int", "Not_Yet_Valid", 1, 0),
        ("leaf expired", host, NOW, 1, "root", "leaf-expired,int",
         "Expired", 1, 0),
        ("intermediate expired", host, NOW, 1, "root", "leaf,int-expired",
         "Expired", 2, 0),
        ("expired intermediate and a good one", host, NOW, 1, "root",
         "leaf,int-expired,int", "None", 0, 0),
        ("two bad intermediates: the first is reported", host, NOW, 1,
         "root", "leaf,int-expired,int-not-ca", "Expired", 2, 0),
        ("intermediate not yet valid", host, NOW, 1, "root",
         "leaf,int-future", "Not_Yet_Valid", 2, 0),
        ("intermediate not a CA", host, NOW, 1, "root", "leaf,int-not-ca",
         "Not_A_CA", 2, 0),
        ("intermediate without basic constraints", host, NOW, 1, "root",
         "leaf,int-no-basic", "Not_A_CA", 2, 0),
        ("intermediate without keyCertSign", host, NOW, 1, "root",
         "leaf,int-no-cert-sign", "Not_A_CA", 2, 0),
        ("intermediate for clients", host, NOW, 1, "root",
         "leaf,int-client-only", "Not_For_Servers", 2, 0),
        ("intermediate for servers", host, NOW, 1, "root",
         "leaf,int-server-eku", "None", 0, 0),
        ("intermediate with unknown critical extension", host, NOW, 1,
         "root", "leaf,int-unknown-critical", "Unknown_Critical", 2, 0),
        ("intermediate with name constraints", host, NOW, 1, "root",
         "leaf,int-name-constraints", "Unsupported_Constraint", 2, 0),
        ("intermediate with name constraints, not critical", host, NOW, 1,
         "root", "leaf,int-name-constraints-noncritical",
         "Unsupported_Constraint", 2, 0),
        ("intermediate with policy constraints", host, NOW, 1, "root",
         "leaf,int-policy-constraints", "Unsupported_Constraint", 2, 0),
        ("intermediate with policy mappings", host, NOW, 1, "root",
         "leaf,int-policy-mappings", "Unsupported_Constraint", 2, 0),
        ("intermediate that inhibits anyPolicy", host, NOW, 1, "root",
         "leaf,int-inhibit-any-policy", "Unsupported_Constraint", 2, 0),
        ("leaf for clients", host, NOW, 1, "root", "leaf-client-only,int",
         "Not_For_Servers", 1, 0),
        ("leaf for key encipherment", host, NOW, 1, "root",
         "leaf-key-encipherment,int", "Not_For_Servers", 1, 0),
        ("leaf without usages", host, NOW, 1, "root", "leaf-no-usages,int",
         "None", 0, 0),
        ("leaf with only a common name", host, NOW, 1, "root",
         "leaf-common-name-only,int", "Name_Mismatch", 1, 0),
        ("wildcard over a top-level domain", "a.org", NOW, 1, "root",
         "leaf-bad-wildcards,int", "Name_Mismatch", 1, 0),
        ("partial wildcard", "foo.example.org", NOW, 1, "root",
         "leaf-bad-wildcards,int", "Name_Mismatch", 1, 0),
        ("two wildcards", "a.b.example.org", NOW, 1, "root",
         "leaf-bad-wildcards,int", "Name_Mismatch", 1, 0),
        ("leaf with unknown critical extension", host, NOW, 1, "root",
         "leaf-unknown-critical,int", "Unknown_Critical", 1, 0),
        ("leaf signed by another key", host, NOW, 1, "root",
         "leaf-bad-signature,int", "Bad_Signature", 1, 0),
        ("leaf by another key identifier", host, NOW, 1, "root",
         "leaf-other-key,int", "Unknown_Issuer", 1, 0),
        ("path length exceeded", host, NOW, 1, "root-pl0",
         "leaf-pl0,int-pl0", "Path_Too_Long", 0, 1),
        ("anchor expired", host, NOW, 1, "root-expired", "leaf,int-old",
         "Expired", 0, 1),
        ("eight in a path", host, NOW, 1, "root", deep(6), "None", 0, 0),
        ("nine in a path", host, NOW, 1, "root", deep(7), "Path_Too_Long",
         8, 0),
        ("ten in a path", host, NOW, 1, "root", deep(8), "Path_Too_Long",
         8, 0),
        ("ten in a path out of order", host, NOW, 1, "root",
         "leaf-deep8,deep-1,deep-2,deep-3,deep-4,deep-5,deep-6,deep-7,"
         "deep-8", "Path_Too_Long", 3, 0),

        #  rose-os.org's chain, from x509.txt's certificates.

        ("rose-os.org", "rose-os.org", ROSE_NOW, 1, "isrg-x1,isrg-x2",
         "rose-leaf,ye2,root-ye,isrg-x2-cross", "None", 0, 0),
        ("rose-os.org: www", "www.rose-os.org", ROSE_NOW, 1, "isrg-x2",
         "rose-leaf,ye2,root-ye", "None", 0, 0),
        ("rose-os.org: by X1 only", "rose-os.org", ROSE_NOW, 1, "isrg-x1",
         "rose-leaf,ye2,root-ye,isrg-x2-cross", "None", 0, 0),
        ("rose-os.org: shuffled", "rose-os.org", ROSE_NOW, 1, "isrg-x1",
         "rose-leaf,isrg-x2-cross,root-ye,ye2", "None", 0, 0),
        ("rose-os.org: X2 missing", "rose-os.org", ROSE_NOW, 1, "isrg-x1",
         "rose-leaf,ye2,root-ye", "Unknown_Issuer", 3, 0),
        ("rose-os.org: another host", "example.org", ROSE_NOW, 1,
         "isrg-x1,isrg-x2", "rose-leaf,ye2,root-ye", "Name_Mismatch", 1, 0),
        ("rose-os.org: expired", "rose-os.org", 1804859895, 1, "isrg-x2",
         "rose-leaf,ye2,root-ye", "Expired", 1, 0),
        ("rose-os.org: last second", "rose-os.org", 1804859894, 1,
         "isrg-x2", "rose-leaf,ye2,root-ye", "None", 0, 0),
        ("rose-os.org: not yet valid", "rose-os.org", 1797083894, 1,
         "isrg-x2", "rose-leaf,ye2,root-ye", "Not_Yet_Valid", 1, 0),
    ]

    with open(os.path.join(out, "paths.txt"), "w", newline="\n") as f:
        for (name, host_name, now, trusted, anchors, chain, reason,
             position, by_anchor) in cases:
            f.write("case %s %s %d %d %s %s %s %d %d\n"
                    % (name.translate(SPACES), host_name, now, trusted,
                       anchors, chain, reason, position, by_anchor))


if __name__ == "__main__":
    main()
