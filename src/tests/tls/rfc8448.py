#!/usr/bin/env python3
"""Convert the traces of RFC 8448 into the lines that tls_test reads (#1863).

    python3 rfc8448.py rfc8448.txt [SECTION] > vectors/rfc8448.txt

from https://www.rfc-editor.org/rfc/rfc8448.txt. SECTION is 3, the simple
1-RTT handshake, by default. Bytes are in hex, with "-" for none, and a
label has "_" for each space:

    message SIDE NAME BYTES
    record SIDE KIND PAYLOAD COMPLETE
    extract NAME SALT IKM SECRET
    derive LABEL PRK HASH INFO EXPANDED
    keys PRK KEY_INFO KEY IV_INFO IV
    finished PRK INFO FINISHED_KEY VERIFY_DATA

in the order of the trace. A message is a handshake message with its
header; a record's PAYLOAD is its plaintext, and COMPLETE the record as
sent, protected or not. The key pairs are left out: X25519 is #1858,
and Rose doesn't offer P-256 key shares.
"""

import re
import sys

STEP = re.compile(r"^   \{(client|server)\}  (.*)$")
FIELD = re.compile(
    r"^      ([A-Za-z][A-Za-z ]*?)(?: \((\d+) octets\))?:(?:  (.*))?$")
MORE = re.compile(r"^         ([0-9a-f]{2}(?: [0-9a-f]{2})*)$")
PAGE = re.compile(r"^(Thomson .*\[Page \d+\]|RFC 8448 .*January 2019)$")


def section_lines(path, number):
    with open(path, encoding="ascii") as f:
        lines = f.read().replace("\f", "").split("\n")
    start = None
    for i, line in enumerate(lines):
        if line.startswith("%d.  " % number):
            start = i + 1
        elif start is not None and re.match(r"^\d+\.  ", line):
            return lines[start:i]
    raise ValueError("no section %d" % number)


def steps(lines):
    """Each step of the trace: (side, heading, {label: bytes})."""
    current = None
    field = None
    for line in lines:
        if PAGE.match(line):
            continue
        step = STEP.match(line)
        if step:
            if current:
                yield current
            current = (step.group(1), step.group(2), {})
            field = None
            continue
        if current is None:
            continue
        match = FIELD.match(line)
        if match:
            label, count, text = match.groups()
            if text == "(empty)":
                text = ""
            if text == "0 (all zero octets)":
                current[2][label] = (b"", None)
                field = None
            else:
                current[2][label] = (bytes.fromhex(text or ""), int(count))
                field = label
            continue
        more = MORE.match(line)
        if more and field:
            data, count = current[2][field]
            current[2][field] = (data + bytes.fromhex(more.group(1)), count)
        elif line.strip():
            field = None
    if current:
        yield current


def hexed(data):
    return data.hex() if data else "-"


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit("usage: rfc8448.py rfc8448.txt [SECTION]")
    number = int(sys.argv[2]) if len(sys.argv) == 3 else 3
    out = sys.stdout
    out.write("# Converted by rfc8448.py from section %d of RFC 8448;"
              " see README.\n" % number)
    for side, heading, fields in steps(section_lines(sys.argv[1], number)):
        if not fields:
            continue
        values = {}
        for label, (data, count) in fields.items():
            if count is not None and len(data) != count:
                raise ValueError("%s: %s is %d octets, not %d"
                                 % (heading, label, len(data), count))
            values[label] = data
        match = re.match(r"construct an? (\w+) handshake message:$", heading)
        if match:
            out.write("message %s %s %s\n" % (
                side, match.group(1), hexed(values[match.group(1)])))
            continue
        match = re.match(r"send (\w+) record:$", heading)
        if match:
            out.write("record %s %s %s %s\n" % (
                side, match.group(1), hexed(values["payload"]),
                hexed(values["complete record"])))
            continue
        match = re.match(r'extract secret "(\w+)":$', heading)
        if match:
            out.write("extract %s %s %s %s\n" % (
                match.group(1), hexed(values["salt"]), hexed(values["IKM"]),
                hexed(values["secret"])))
            continue
        match = re.match(r'(?:derive secret(?: for \w+)?|generate resumption'
                         r' secret) "tls13 ([a-z ]+)":$', heading)
        if match:
            out.write("derive %s %s %s %s %s\n" % (
                match.group(1).replace(" ", "_"), hexed(values["PRK"]),
                hexed(values["hash"]), hexed(values["info"]),
                hexed(values["expanded"])))
            continue
        if re.match(r"derive (write|read) traffic keys for \w+ data:$",
                    heading):
            out.write("keys %s %s %s %s %s\n" % (
                hexed(values["PRK"]), hexed(values["key info"]),
                hexed(values["key expanded"]), hexed(values["iv info"]),
                hexed(values["iv expanded"])))
            continue
        if heading == 'calculate finished "tls13 finished":':
            if values["hash"]:
                raise ValueError("finished with a hash")
            out.write("finished %s %s %s %s\n" % (
                hexed(values["PRK"]), hexed(values["info"]),
                hexed(values["expanded"]), hexed(values["finished"])))
            continue
        if heading.startswith("create an ephemeral "):
            continue
        raise ValueError("step not understood: " + heading)


if __name__ == "__main__":
    main()
