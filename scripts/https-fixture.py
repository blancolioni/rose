#!/usr/bin/env python3
"""The https server of the boot tests (#1867).

QEMU runs this for each TCP connection to 10.0.2.100 port 443
(scripts/qemu-test-lib.sh), with the connection on standard input and
output. It speaks TLS 1.3 only, with Python's ssl over memory buffers,
answers one request, sends close_notify, which Rose's client needs
before it takes the body as whole, and ends, which closes the
connection.

The certificate depends on the name the client asks for (SNI), so that
one fixture gives each case that the boot test checks. The certificates
are in scripts/tls-fixture, which scripts/make-tls-fixture makes:

    good.test     good.pem, under the test CA, until 2049
    expired.test  expired.pem, under the test CA, which expired in 2021
    unknown.test  unknown.pem, under another CA, which no one trusts
    wrong.test    good.pem again, which is for good.test
    anything else good.pem

The paths it answers are those of scripts/http-fixture.sh:

    /hello.txt  a line, with a Content-Length
    anything    else 404, with a short body
"""

import os
import ssl
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
FIXTURE = os.path.join(HERE, "tls-fixture")

CERTIFICATES = {
    "good.test": "good",
    "expired.test": "expired",
    "unknown.test": "unknown",
    "wrong.test": "good",
}


def context(name):
    """A TLS 1.3 server context with the certificate NAME."""
    result = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    result.minimum_version = ssl.TLSVersion.TLSv1_3
    result.load_cert_chain(os.path.join(FIXTURE, name + ".pem"),
                           os.path.join(FIXTURE, name + ".key"))
    return result


def choose(connection, server_name, _context):
    """The SNI callback: the certificate for SERVER_NAME."""
    if server_name in CERTIFICATES:
        connection.context = context(CERTIFICATES[server_name])


def response(target):
    """The response to a GET of TARGET."""
    if target == "/hello.txt":
        status, text = "200 OK", "Hello from the https fixture.\n"
    else:
        status, text = "404 Not Found", "not found\n"
    return ("HTTP/1.1 " + status + "\r\n"
            "Content-Type: text/plain\r\n"
            "Content-Length: " + str(len(text)) + "\r\n"
            "Connection: close\r\n\r\n" + text).encode("ascii")


def main():
    default = context("good")
    default.sni_callback = choose
    incoming = ssl.MemoryBIO()
    outgoing = ssl.MemoryBIO()
    tls = default.wrap_bio(incoming, outgoing, server_side=True)

    def flush():
        data = outgoing.read()
        if data:
            os.write(1, data)

    def step(operation):
        """Run OPERATION, sending what it writes and reading what it
        needs, until it is done."""
        while True:
            try:
                result = operation()
                flush()
                return result
            except ssl.SSLWantReadError:
                flush()
                data = os.read(0, 16384)
                if not data:
                    raise EOFError("the client closed the connection")
                incoming.write(data)

    step(tls.do_handshake)

    request = b""
    while b"\r\n\r\n" not in request:
        request += step(lambda: tls.read(4096))
    words = request.split(b"\r\n", 1)[0].split()
    target = words[1].decode("ascii", "replace") if len(words) > 1 else ""

    step(lambda: tls.write(response(target)))

    # close_notify: unwrap sends it, and then waits for the client's,
    # which this fixture doesn't need.
    try:
        tls.unwrap()
    except ssl.SSLWantReadError:
        pass
    flush()


if __name__ == "__main__":
    try:
        main()
    except (OSError, EOFError, ssl.SSLError) as error:
        # A refused certificate ends the handshake with the client's
        # alert, which is what the boot test expects for most names.
        print("https-fixture:", error, file=sys.stderr)
        sys.exit(0)
