"""The package format of ADR 0077, section 1, for the host tools:
make-package, make-package-key, check-package, make-index, check-index
and test-packages load this file. The index of a package source (section
7) is at the end.

A package is a zip archive (ADR 0074) of

    manifest              what the package is and what it installs
    bin/<command>         each command's executable
    bin/<command>.caps    its caps file, if it asks for caps (#2117)
    library/...           the package's files
    signature             a signature of the manifest

The manifest is text: UTF-8, one entry to a line, each line ended by a
line feed, its fields separated by one space. Its lines come in this
order, and each kind of line after the first eight is sorted, so that one
package has exactly one manifest:

    format 1
    package Language.Leander
    version 0.1.0
    state 0
    series 0.6
    level 1427
    target i686
    summary A lazy functional language, close to Haskell
    keyword <word>
    command <name> <SHA-256 of bin/<name>> [<SHA-256 of bin/<name>.caps>]
    file library/<path> <SHA-256>
    needs <package> <major> <lowest version>

A command's line gives its caps file's hash only if the package has one:
a command with no caps file asks for no caps.

The summary and the keywords say what the package is (#2420), for
florist search and the sources' pages. The summary is printable ASCII, at
most 100 characters, not starting or ending with a space. A keyword is
lower-case letters and digits, in parts joined by single dashes, at most
32 characters. A package has a summary and one to 16 keywords.

The signature is 96 bytes: the SHA-256 of the signing key's public point
(its key id), then r and s, each 32 bytes, big-endian, of an ECDSA P-256
signature with SHA-256 of the manifest's bytes. This file signs
deterministically (RFC 6979), so the same manifest and key always give
the same archive.

The ECDSA here is plain Python, because the build machines don't all have
openssl's command or Python's cryptography module. It signs only on the
build machine, with keys that it is given; Rose verifies with its own
Rose.Crypto.ECDSA (#1860).
"""

import binascii
import datetime
import fnmatch
import hashlib
import hmac
import io
import os
import re
import secrets
import struct
import zipfile

# ----------------------------------------------------------------------
# P-256 (FIPS 186-5, SEC 2)

P = 0xFFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF
A = P - 3
B = 0x5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B
N = 0xFFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551
G = (0x6B17D1F2E12C4247F8BCE6E563A440F277037D812DEB33A0F4A13945D898C296,
     0x4FE342E2FE1A7F9B8EE7EB4A7C0F9E162BCE33576B315ECECBB6406837BF51F5)


def on_curve(point):
    """Whether POINT, a pair of integers, is a point of P-256."""
    x, y = point
    return (0 <= x < P and 0 <= y < P
            and (y * y - (x * x * x + A * x + B)) % P == 0)


def _add(p1, p2):
    # Affine addition; None is the point at infinity.
    if p1 is None:
        return p2
    if p2 is None:
        return p1
    x1, y1 = p1
    x2, y2 = p2
    if x1 == x2:
        if (y1 + y2) % P == 0:
            return None
        slope = (3 * x1 * x1 + A) * pow(2 * y1, -1, P) % P
    else:
        slope = (y2 - y1) * pow(x2 - x1, -1, P) % P
    x3 = (slope * slope - x1 - x2) % P
    return (x3, (slope * (x1 - x3) - y1) % P)


def _multiply(k, point):
    result = None
    addend = point
    while k:
        if k & 1:
            result = _add(result, addend)
        addend = _add(addend, addend)
        k >>= 1
    return result


def public_point(private):
    """The public point of the private scalar PRIVATE."""
    if not 1 <= private < N:
        raise ValueError("a private key must be between 1 and n - 1")
    return _multiply(private, G)


def point_bytes(point):
    """POINT as 64 bytes, x then y, big-endian."""
    return point[0].to_bytes(32, "big") + point[1].to_bytes(32, "big")


def key_id(point):
    """The key id of a public point: the SHA-256 of its 64 bytes."""
    return hashlib.sha256(point_bytes(point)).digest()


def _bits_to_int(data):
    # SHA-256 is as long as n, so no bits are dropped (RFC 6979, 2.3.2).
    return int.from_bytes(data, "big")


def _nonce(private, digest):
    # RFC 6979, section 3.2, with HMAC-SHA-256.
    x = private.to_bytes(32, "big")
    h = (_bits_to_int(digest) % N).to_bytes(32, "big")
    v = b"\x01" * 32
    k = b"\x00" * 32
    k = hmac.new(k, v + b"\x00" + x + h, hashlib.sha256).digest()
    v = hmac.new(k, v, hashlib.sha256).digest()
    k = hmac.new(k, v + b"\x01" + x + h, hashlib.sha256).digest()
    v = hmac.new(k, v, hashlib.sha256).digest()
    while True:
        v = hmac.new(k, v, hashlib.sha256).digest()
        candidate = _bits_to_int(v)
        if 1 <= candidate < N:
            return candidate
        k = hmac.new(k, v + b"\x00", hashlib.sha256).digest()
        v = hmac.new(k, v, hashlib.sha256).digest()


def sign(private, message):
    """The ECDSA signature (r, s) of MESSAGE, with SHA-256, by PRIVATE."""
    digest = hashlib.sha256(message).digest()
    e = _bits_to_int(digest)
    while True:
        k = _nonce(private, digest)
        r = _multiply(k, G)[0] % N
        s = pow(k, -1, N) * (e + r * private) % N
        if r and s:
            return r, s
        # Not reached in practice: RFC 6979 would take the next k.
        digest = hashlib.sha256(digest).digest()


def verify(point, message, r, s):
    """Whether (R, S) is a signature of MESSAGE, with SHA-256, by the key
    whose public point is POINT."""
    if not on_curve(point) or not (1 <= r < N and 1 <= s < N):
        return False
    e = _bits_to_int(hashlib.sha256(message).digest())
    w = pow(s, -1, N)
    total = _add(_multiply(e * w % N, G), _multiply(r * w % N, point))
    return total is not None and total[0] % N == r


# ----------------------------------------------------------------------
# Key files

PRIVATE_HEADER = "rose package key"
PUBLIC_HEADER = "rose package public key"
USES = ("test", "release", "nightly")


class Key:
    """A key as its file gives it: its use, its public point, and its
    private scalar if the file has it."""

    def __init__(self, use, point, private=None):
        self.use = use
        self.point = point
        self.private = private
        self.id = key_id(point)

    def public_text(self):
        return (PUBLIC_HEADER + "\n"
                + "curve P-256\n"
                + "use " + self.use + "\n"
                + "public " + point_bytes(self.point).hex() + "\n")

    def private_text(self):
        return (PRIVATE_HEADER + "\n"
                + "curve P-256\n"
                + "use " + self.use + "\n"
                + "private " + self.private.to_bytes(32, "big").hex() + "\n"
                + "public " + point_bytes(self.point).hex() + "\n")


def new_key(use):
    """A new key for USE, test, release or nightly."""
    if use not in USES:
        raise ValueError("a key's use is test, release or nightly")
    private = 1 + secrets.randbelow(N - 1)
    return Key(use, public_point(private), private)


def read_key(path):
    """The key in the file PATH, private or public. A private key file
    gives its public point too, which must be its private key's."""
    with open(path, encoding="utf-8") as f:
        lines = f.read().split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    if not lines or lines[0] not in (PRIVATE_HEADER, PUBLIC_HEADER):
        raise ValueError(path + ": not a package key file")
    is_private = lines[0] == PRIVATE_HEADER
    fields = {}
    for line in lines[1:]:
        name, _, value = line.partition(" ")
        if name in fields or not value:
            raise ValueError(path + ": bad line: " + line)
        fields[name] = value
    expected = {"curve", "use", "public"} | ({"private"} if is_private
                                              else set())
    if set(fields) != expected:
        raise ValueError(path + ": wants the lines "
                         + ", ".join(sorted(expected)))
    if fields["curve"] != "P-256":
        raise ValueError(path + ": the curve must be P-256")
    if fields["use"] not in USES:
        raise ValueError(path + ": a key's use is test, release or "
                         "nightly")
    public = bytes.fromhex(fields["public"])
    if len(public) != 64:
        raise ValueError(path + ": a public point is 64 bytes")
    point = (int.from_bytes(public[:32], "big"),
             int.from_bytes(public[32:], "big"))
    if not on_curve(point):
        raise ValueError(path + ": the public point isn't on P-256")
    private = None
    if is_private:
        raw = bytes.fromhex(fields["private"])
        if len(raw) != 32:
            raise ValueError(path + ": a private key is 32 bytes")
        private = int.from_bytes(raw, "big")
        if public_point(private) != point:
            raise ValueError(path + ": the public point isn't the private "
                             "key's")
    return Key(fields["use"], point, private)


# ----------------------------------------------------------------------
# Versions (ADR 0077, section 9)

# A nightly build's version ends with -dev.YYYYMMDD, the build's date: a
# month from 01 to 12 and a day from 01 to 31 (#2387).
VERSION = re.compile(
    r"(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)"
    r"(-rc[1-9][0-9]*|-dev"
    r"|-dev\.[0-9]{4}(?:0[1-9]|1[0-2])(?:0[1-9]|[12][0-9]|3[01]))?\Z")


def parse_version(text):
    """TEXT as a tuple that sorts as versions do: a -dev build, then the
    nightly builds in order of their dates, then the release candidates,
    then the release. None if it isn't a version."""
    m = VERSION.match(text)
    if not m:
        return None
    major, minor, patch = (int(m.group(i)) for i in (1, 2, 3))
    suffix = m.group(4)
    if suffix is None:
        rank = (3, 0)
    elif suffix == "-dev":
        rank = (0, 0)
    elif suffix.startswith("-dev."):
        rank = (1, int(suffix[5:]))
    else:
        rank = (2, int(suffix[3:]))
    return (major, minor, patch) + rank


def version_kind(text):
    """What the version TEXT is: "dev", "nightly", "candidate" or
    "release"."""
    suffix = VERSION.match(text).group(4)
    if suffix is None:
        return "release"
    if suffix == "-dev":
        return "dev"
    if suffix.startswith("-dev."):
        return "nightly"
    return "candidate"


def signing_problem(version, use):
    """Why a key of USE mustn't sign VERSION, or None if it may: a test
    key signs anything, a release key no -dev version, nightly or not,
    and a nightly key only a nightly one (ADR 0077, section 9; #2387)."""
    kind = version_kind(version)
    if use == "release" and kind in ("dev", "nightly"):
        return "a -dev version is signed by a release key"
    if use == "nightly" and kind != "nightly":
        return "a version that isn't a nightly one is signed by a nightly key"
    return None


def major_of(text):
    """The major of the version TEXT: its first number, or 0.MINOR below
    1.0.0."""
    m = VERSION.match(text)
    if m.group(1) == "0":
        return "0." + m.group(2)
    return m.group(1)


MAJOR = re.compile(r"(0\.(0|[1-9][0-9]*)|[1-9][0-9]*)\Z")

# ----------------------------------------------------------------------
# The manifest

IDENTIFIER = r"[A-Za-z][A-Za-z0-9]*(?:_[A-Za-z0-9]+)*"
PACKAGE_NAME = re.compile(IDENTIFIER + r"(?:\." + IDENTIFIER + r")*\Z")
COMMAND_NAME = re.compile(r"[a-z][a-z0-9_]*(?:-[a-z0-9_]+)*\Z")
PATH_PART = re.compile(r"[A-Za-z0-9_+][A-Za-z0-9._+-]*\Z")
SHA256 = re.compile(r"[0-9a-f]{64}\Z")
SERIES = re.compile(r"(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\Z")
NUMBER = re.compile(r"(0|[1-9][0-9]*)\Z")
TARGETS = ("i686", "x86_64")
FORMAT = "1"
HEADER = ("format", "package", "version", "state", "series", "level",
          "target")
SUMMARY = re.compile(r"[!-~](?:[ -~]*[!-~])?\Z")
MAX_SUMMARY = 100
KEYWORD = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+)*\Z")
MAX_KEYWORD = 32
MAX_KEYWORDS = 16


def summary_problem(text):
    """What is wrong with the summary TEXT, or None."""
    if not SUMMARY.match(text):
        return ("a summary is printable ASCII, not starting or ending with "
                "a space")
    if len(text) > MAX_SUMMARY:
        return "a summary is at most %d characters" % MAX_SUMMARY
    return None


def keyword_problem(word):
    """What is wrong with the keyword WORD, or None."""
    if not KEYWORD.match(word):
        return ("a keyword is lower-case letters and digits, in parts "
                "joined by single dashes, not '%s'" % word)
    if len(word) > MAX_KEYWORD:
        return "a keyword is at most %d characters" % MAX_KEYWORD
    return None


def check_library_path(path):
    """Whether PATH, below library/, is one that a package may hold: parts
    of letters, digits and ._+-, none of them . or .., and none starting
    with . or -."""
    parts = path.split("/")
    return all(PATH_PART.match(p) and p not in (".", "..") for p in parts)


def sha256(data):
    return hashlib.sha256(data).hexdigest()


class Manifest:
    """What a manifest says."""

    def __init__(self, package, version, state, series, level, target,
                 summary="", keywords=()):
        self.package = package
        self.version = version
        self.state = state
        self.series = series
        self.level = level
        self.target = target
        self.summary = summary
        self.keywords = set(keywords)
        self.commands = {}    # name -> (executable's hash, caps' hash
        #                               or None, with no caps file)
        self.files = {}       # path below library/ -> hash
        self.needs = {}       # (package, major) -> lowest version

    def text(self):
        lines = ["format " + FORMAT,
                 "package " + self.package,
                 "version " + self.version,
                 "state " + str(self.state),
                 "series " + self.series,
                 "level " + str(self.level),
                 "target " + self.target,
                 "summary " + self.summary]
        lines += ["keyword " + word for word in sorted(self.keywords)]
        for name in sorted(self.commands):
            exe, caps = self.commands[name]
            lines.append("command " + name + " " + exe
                         + ("" if caps is None else " " + caps))
        for path in sorted(self.files):
            lines.append("file library/" + path + " " + self.files[path])
        for package, major in sorted(self.needs):
            lines.append("needs " + package + " " + major + " "
                         + self.needs[(package, major)])
        return "".join(line + "\n" for line in lines)

    def entries(self):
        """The archive's entries that the manifest gives a hash for, with
        each hash."""
        result = {}
        for name, (exe, caps) in self.commands.items():
            result["bin/" + name] = exe
            if caps is not None:
                result["bin/" + name + ".caps"] = caps
        for path, digest in self.files.items():
            result["library/" + path] = digest
        return result


def parse_manifest(data):
    """The manifest whose bytes are DATA, and a list of the problems
    found: if there are any, the manifest is None."""
    problems = []
    try:
        text = data.decode("utf-8")
    except UnicodeDecodeError:
        return None, ["manifest: not UTF-8"]
    if not text.endswith("\n"):
        return None, ["manifest: the last line has no line feed"]
    lines = text[:-1].split("\n")
    if len(lines) < len(HEADER):
        return None, ["manifest: it needs the lines " + ", ".join(HEADER)]

    header = {}
    for index, keyword in enumerate(HEADER):
        line = lines[index]
        fields = line.split(" ")
        if len(fields) != 2 or fields[0] != keyword:
            problems.append("manifest: line %d: wanted '%s <value>', found "
                            "'%s'" % (index + 1, keyword, line))
        else:
            header[keyword] = fields[1]
    if problems:
        return None, problems

    if header["format"] != FORMAT:
        problems.append("manifest: format %s, not %s"
                        % (header["format"], FORMAT))
    if not PACKAGE_NAME.match(header["package"]):
        problems.append("manifest: bad package name " + header["package"])
    if parse_version(header["version"]) is None:
        problems.append("manifest: bad version " + header["version"])
    for keyword in ("state", "level"):
        if not NUMBER.match(header[keyword]):
            problems.append("manifest: bad %s %s"
                            % (keyword, header[keyword]))
    if not SERIES.match(header["series"]):
        problems.append("manifest: bad series " + header["series"])
    if header["target"] not in TARGETS:
        problems.append("manifest: bad target " + header["target"])
    if problems:
        return None, problems

    manifest = Manifest(header["package"], header["version"],
                        int(header["state"]), header["series"],
                        int(header["level"]), header["target"])

    number = len(HEADER) + 1
    if len(lines) < number or not lines[number - 1].startswith("summary "):
        return None, ["manifest: line %d: wanted 'summary <text>'" % number]
    manifest.summary = lines[number - 1][len("summary "):]
    problem = summary_problem(manifest.summary)
    if problem:
        return None, ["manifest: line %d: %s" % (number, problem)]

    order = {"keyword": 0, "command": 1, "file": 2, "needs": 3}
    last_kind = 0
    last_key = None
    for index in range(len(HEADER) + 1, len(lines)):
        number = index + 1
        line = lines[index]
        fields = line.split(" ")
        kind = fields[0]
        if kind not in order:
            problems.append("manifest: line %d: unknown line '%s'"
                            % (number, line))
            continue
        if order[kind] < last_kind:
            problems.append("manifest: line %d: %s lines come before %s"
                            % (number, kind,
                               [k for k, v in order.items()
                                if v == last_kind][0]))
            continue
        if order[kind] > last_kind:
            last_kind = order[kind]
            last_key = None

        if kind == "keyword":
            problem = (keyword_problem(fields[1]) if len(fields) == 2
                       else "wanted 'keyword <word>'")
            if problem:
                problems.append("manifest: line %d: %s" % (number, problem))
                continue
            if len(manifest.keywords) == MAX_KEYWORDS:
                problems.append("manifest: line %d: more than %d keywords"
                                % (number, MAX_KEYWORDS))
                continue
            key = fields[1]
            if last_key is not None and key <= last_key:
                problems.append("manifest: line %d: keyword lines must be "
                                "sorted, each once" % number)
                continue
            last_key = key
            manifest.keywords.add(key)
            continue
        elif kind == "command":
            if (len(fields) not in (3, 4)
                    or not COMMAND_NAME.match(fields[1])
                    or not all(SHA256.match(f) for f in fields[2:])):
                problems.append("manifest: line %d: wanted 'command <name> "
                                "<sha256> [<sha256>]'" % number)
                continue
            key = fields[1]
            value = (fields[2], fields[3] if len(fields) == 4 else None)
            table = manifest.commands
        elif kind == "file":
            if (len(fields) != 3 or not fields[1].startswith("library/")
                    or not check_library_path(fields[1][len("library/"):])
                    or not SHA256.match(fields[2])):
                problems.append("manifest: line %d: wanted 'file "
                                "library/<path> <sha256>'" % number)
                continue
            key = fields[1][len("library/"):]
            value = fields[2]
            table = manifest.files
        else:
            if (len(fields) != 4 or not PACKAGE_NAME.match(fields[1])
                    or not MAJOR.match(fields[2])
                    or parse_version(fields[3]) is None):
                problems.append("manifest: line %d: wanted 'needs <package> "
                                "<major> <version>'" % number)
                continue
            if major_of(fields[3]) != fields[2]:
                problems.append("manifest: line %d: %s isn't in major %s"
                                % (number, fields[3], fields[2]))
                continue
            if fields[1] == manifest.package:
                problems.append("manifest: line %d: the package needs "
                                "itself" % number)
                continue
            key = (fields[1], fields[2])
            value = fields[3]
            table = manifest.needs

        if last_key is not None and key <= last_key:
            problems.append("manifest: line %d: %s lines must be sorted, "
                            "each once" % (number, kind))
            continue
        last_key = key
        table[key] = value

    if not manifest.keywords:
        problems.append("manifest: the package has no keywords")
    if not manifest.commands and not manifest.files:
        problems.append("manifest: the package has no commands and no "
                        "files")
    if problems:
        return None, problems
    if manifest.text().encode("utf-8") != data:
        # Not reached if the checks above are right: a manifest that
        # passes them is the one that its contents give.
        return None, ["manifest: not in its canonical form"]
    return manifest, []


# ----------------------------------------------------------------------
# Releases (ADR 0077, section 9; #2072)
#
# A MINOR or PATCH release keeps its major's promise. compare_releases
# checks what can be checked of it against the previous release in the
# major: each command's signature, from the metadata that idle puts in
# its executable's .rose_command section (ADR 0002), the library's paths
# and the state version. Exports (ADR 0029, section 5) join it when IDL
# gains the Exports aspect; no package declares any yet.

COMMAND_SECTION = b".rose_command"


def command_metadata(data):
    """The text of the .rose_command section of the ELF executable DATA,
    32-bit or 64-bit, or None if it isn't one or has no such section."""
    try:
        return _elf_section(data, COMMAND_SECTION)
    except (struct.error, ValueError, IndexError, UnicodeDecodeError):
        return None


def _elf_section(data, wanted):
    if data[:4] != b"\x7fELF" or data[4] not in (1, 2) \
       or data[5] not in (1, 2):
        return None
    end = "<" if data[5] == 1 else ">"
    if data[4] == 2:
        shoff, = struct.unpack_from(end + "Q", data, 0x28)
        shentsize, shnum, shstrndx = struct.unpack_from(end + "HHH", data,
                                                        0x3A)
        header = end + "IIQQQQIIQQ"
    else:
        shoff, = struct.unpack_from(end + "I", data, 0x20)
        shentsize, shnum, shstrndx = struct.unpack_from(end + "HHH", data,
                                                        0x2E)
        header = end + "IIIIIIIIII"
    if shoff == 0:
        return None

    def section(index):
        # name, type, flags, address, offset, size, link, ...
        return struct.unpack_from(header, data, shoff + index * shentsize)

    if shnum == 0:          # more than 0xFF00 sections: count in section 0
        shnum = section(0)[5]
    if shstrndx == 0xFFFF:  # SHN_XINDEX: the index is in section 0's link
        shstrndx = section(0)[6]
    names = section(shstrndx)[4]
    for index in range(shnum):
        fields = section(index)
        start = names + fields[0]
        name = data[start:data.index(b"\0", start)]
        if name == wanted:
            if fields[1] == 8:      # SHT_NOBITS
                return None
            return data[fields[4]:fields[4] + fields[5]].decode("utf-8")
    return None


# Keys that describe a command for people, and say nothing about how it is
# called.
DESCRIPTIVE_KEYS = {"rose-command", "version", "title", "copyright",
                    "authors", "license", "help-footer", "summary",
                    "description", "help"}

# Keys that say where something goes in the launch call or the command's
# own caps. Petal reads them from the same metadata as it binds, so they
# may move from one release to the next: only their presence is compared.
PLACEMENT_KEYS = {"place", "selector", "member", "system", "result",
                  "saved", "previous", "interrupt"}


class Signature:
    """What a command promises: its names, its roles, its streams and
    type parameters, and its arguments, from its metadata."""

    def __init__(self):
        self.command = None        # the qualified name
        self.name = None
        self.roles = set()         # the lines that grant it caps
        self.streams = set()       # stream NAME [what it carries]
        self.parameters = []
        self.arguments = []        # (name, frozenset of its lines)

    def argument(self, name):
        for argument, lines in self.arguments:
            if argument == name:
                return lines
        return None

    def positional(self):
        """The names of the arguments given by position, in order."""
        return [name for name, lines in self.arguments
                if not any(line.startswith("short ") for line in lines)
                and "mode out" not in lines
                and not any(line.startswith("view ") for line in lines)]


def parse_signature(text):
    """The Signature of the metadata TEXT."""
    signature = Signature()
    current = None
    for line in text.split("\n"):
        if not line:
            continue
        key, _, value = line.partition(" ")
        if key in DESCRIPTIVE_KEYS:
            continue
        if key == "argument":
            current = (value, set())
            signature.arguments.append(current)
            continue
        if current is not None:
            if key in ("place", "selector"):
                continue
            if key in PLACEMENT_KEYS:
                current[1].add(key)
            else:
                current[1].add(line)
            continue
        if key == "command":
            signature.command = value
        elif key == "name":
            signature.name = value
        elif key == "package":
            pass                    # the manifest's, compared there
        elif key in ("role", "optional", "category", "library"):
            signature.roles.add(line)
        elif key == "cap":
            # cap NAME INTERFACE N: which cap of the launch it is
            signature.roles.add(" ".join(line.split(" ")[:3]))
        elif key == "stream":
            fields = value.split(" ")
            signature.streams.add(" ".join(fields[:1] + fields[2:]))
        elif key == "parameter":
            signature.parameters.append(value)
        elif key in PLACEMENT_KEYS:
            continue
        else:
            signature.roles.add(line)
    signature.arguments = [(name, frozenset(lines))
                           for name, lines in signature.arguments]
    return signature


def release_kind(old, new):
    """"patch" or "minor" if the version NEW is a later release in the
    same major as OLD, else None."""
    if major_of(old) != major_of(new):
        return None
    old_parsed, new_parsed = parse_version(old), parse_version(new)
    if new_parsed <= old_parsed:
        return None
    # Below 1.0.0 the major is 0.MINOR, so every later release in it is
    # a patch release.
    return "patch" if old_parsed[:2] == new_parsed[:2] else "minor"


def compare_signatures(command, old, new, kind):
    """The problems of the signature NEW of COMMAND against OLD, in a
    release of KIND."""
    problems = []
    where = "command %s: " % command
    if old.command != new.command:
        problems.append(where + "its qualified name was %s, and is %s"
                        % (old.command, new.command))
    if old.parameters != new.parameters:
        problems.append(where + "its type parameters changed")
    for line in sorted(old.streams - new.streams):
        problems.append(where + "the stream \"%s\" is gone or changed"
                        % line)
    for line in sorted(new.streams - old.streams):
        problems.append(where + "the stream \"%s\" is new" % line)
    for line in sorted(old.roles - new.roles):
        problems.append(where + "\"%s\" is gone or changed" % line)
    if kind == "patch":
        for line in sorted(new.roles - old.roles):
            problems.append(where + "\"%s\" is new, and a patch release "
                            "adds nothing" % line)
    for name, lines in old.arguments:
        now = new.argument(name)
        if now is None:
            problems.append(where + "the argument %s is gone" % name)
        elif now != lines:
            changes = sorted(lines - now) + sorted(now - lines)
            problems.append(where + "the argument %s changed: %s"
                            % (name, ", ".join(changes)))
    for name, lines in new.arguments:
        if old.argument(name) is not None:
            continue
        if kind == "patch":
            problems.append(where + "the argument %s is new, and a patch "
                            "release adds nothing" % name)
        elif ("mode out" not in lines
              and not any(line.startswith(("default ", "view"))
                          for line in lines)):
            problems.append(where + "the new argument %s has no default"
                            % name)
    old_positional = [name for name in old.positional()
                      if new.argument(name) is not None]
    if new.positional()[:len(old_positional)] != old_positional:
        problems.append(where + "the order of its positional arguments "
                        "changed: %s, then %s"
                        % (" ".join(old.positional()) or "none",
                           " ".join(new.positional()) or "none"))
    return problems


def compare_releases(old_path, manifest, contents):
    """The problems of the package that MANIFEST and CONTENTS make, against
    the previous release of its major, in the archive OLD_PATH."""
    try:
        archive = zipfile.ZipFile(old_path)
    except (OSError, zipfile.BadZipFile) as error:
        return ["%s: not a zip archive: %s" % (old_path, error)]
    with archive:
        try:
            old, problems = parse_manifest(archive.read("manifest"))
        except KeyError:
            return ["%s has no manifest" % old_path]
        if problems:
            return ["%s: %s" % (old_path, p) for p in problems]
        if old.package != manifest.package:
            return ["%s is %s, not %s" % (old_path, old.package,
                                           manifest.package)]
        if old.target != manifest.target:
            return ["%s is for %s, not %s" % (old_path, old.target,
                                               manifest.target)]
        kind = release_kind(old.version, manifest.version)
        if kind is None:
            return ["%s %s doesn't follow %s in the same major"
                    % (manifest.package, manifest.version, old.version)]
        old_commands = {}
        for name in old.commands:
            try:
                old_commands[name] = archive.read("bin/" + name)
            except KeyError:
                return ["%s has no bin/%s" % (old_path, name)]

    problems = []
    for name in sorted(old.commands):
        if name not in manifest.commands:
            problems.append("command %s is gone" % name)
            continue
        old_text = command_metadata(old_commands[name])
        new_text = command_metadata(contents["bin/" + name])
        if old_text is None or new_text is None:
            problems.append("command %s: %s has no command metadata"
                            % (name, "the previous release's"
                               if old_text is None else "the new one"))
            continue
        problems += compare_signatures(name, parse_signature(old_text),
                                       parse_signature(new_text), kind)
    new_files = {path[len("library/"):] for path in contents
                 if path.startswith("library/")}
    for path in sorted(set(old.files) - new_files):
        problems.append("library/%s is gone" % path)
    if kind == "patch":
        for name in sorted(set(manifest.commands) - set(old.commands)):
            problems.append("command %s is new, and a patch release adds "
                            "nothing" % name)
        for path in sorted(new_files - set(old.files)):
            problems.append("library/%s is new, and a patch release adds "
                            "nothing" % path)
    if manifest.state < old.state:
        problems.append("the state version went down, from %d to %d"
                        % (old.state, manifest.state))
    elif kind == "patch" and manifest.state != old.state:
        problems.append("the state version changed, from %d to %d, and a "
                        "patch release adds nothing"
                        % (old.state, manifest.state))
    return ["against %s %s: %s" % (old.package, old.version, p)
            for p in problems]


def previous_release(directory, package, version, target):
    """The archive in DIRECTORY of the newest release of PACKAGE for
    TARGET that VERSION follows in its major, or None."""
    best = None
    for entry in sorted(os.listdir(directory)):
        if not entry.endswith(".zip"):
            continue
        path = os.path.join(directory, entry)
        try:
            with zipfile.ZipFile(path) as archive:
                old, problems = parse_manifest(archive.read("manifest"))
        except (OSError, zipfile.BadZipFile, KeyError):
            continue
        if (problems or old.package != package or old.target != target
                or release_kind(old.version, version) is None):
            continue
        if best is None or parse_version(old.version) > best[0]:
            best = (parse_version(old.version), path)
    return None if best is None else best[1]


# ----------------------------------------------------------------------
# Archives

SIGNATURE_LENGTH = 96
FIXED_TIME = (1980, 1, 1, 0, 0, 0)


def archive_name(package, version):
    """The file name of a package's archive: its name in lower case, with
    a dash for each dot and underscore, then its version."""
    return (package.lower().replace(".", "-").replace("_", "-") + "-"
            + version + ".zip")


def write_package(output, manifest, contents, key, store=()):
    """Write the package OUTPUT: MANIFEST, whose hashes are filled in from
    CONTENTS, a dictionary from each entry's path to its bytes, signed by
    KEY. Entries whose paths match a pattern of STORE are stored, not
    deflated, as are the manifest and the signature."""
    if key.private is None:
        raise ValueError("signing needs a private key")
    if VERSION.match(manifest.version):
        if version_kind(manifest.version) == "dev" and key.use != "test":
            raise ValueError("a -dev version is signed only with a test key")
        if signing_problem(manifest.version, key.use):
            raise ValueError("a %s key doesn't sign %s"
                             % (key.use, manifest.version))
    for path, data in contents.items():
        if path.startswith("library/"):
            manifest.files[path[len("library/"):]] = sha256(data)
    for name in list(manifest.commands):
        caps = contents.get("bin/" + name + ".caps")
        manifest.commands[name] = (
            sha256(contents["bin/" + name]),
            None if caps is None else sha256(caps))
    text = manifest.text().encode("utf-8")
    checked, problems = parse_manifest(text)
    if problems:
        raise ValueError("; ".join(problems))
    if set(checked.entries()) != set(contents):
        raise ValueError("entries without a manifest line: "
                         + ", ".join(sorted(set(contents)
                                            - set(checked.entries()))))
    r, s = sign(key.private, text)
    signature = key.id + r.to_bytes(32, "big") + s.to_bytes(32, "big")

    def entry(archive, path, data, executable=False):
        info = zipfile.ZipInfo(path, date_time=FIXED_TIME)
        stored = (path in ("manifest", "signature")
                  or any(fnmatch.fnmatchcase(path, p) for p in store))
        info.compress_type = (zipfile.ZIP_STORED if stored
                              else zipfile.ZIP_DEFLATED)
        info.external_attr = (0o755 if executable else 0o644) << 16
        info.create_system = 3
        archive.writestr(info, data)

    with zipfile.ZipFile(output, "w") as archive:
        entry(archive, "manifest", text)
        for path in sorted(contents):
            executable = (path.startswith("bin/")
                          and not path.endswith(".caps"))
            entry(archive, path, contents[path], executable)
        entry(archive, "signature", signature)


def check_package(path, keys):
    """The problems of the package PATH, checked against the trusted
    KEYS, and its manifest if it has one that parses."""
    problems = []
    try:
        archive = zipfile.ZipFile(path)
    except (OSError, zipfile.BadZipFile) as error:
        return ["not a zip archive: " + str(error)], None
    with archive:
        names = [info.filename for info in archive.infolist()]
        seen = set()
        for name in names:
            if name in seen:
                problems.append("entry %s is in the archive twice" % name)
            seen.add(name)
        if "manifest" not in seen:
            return problems + ["the archive has no manifest"], None
        if "signature" not in seen:
            problems.append("the archive has no signature")

        manifest_bytes = archive.read("manifest")
        manifest, manifest_problems = parse_manifest(manifest_bytes)
        problems += manifest_problems

        if manifest is not None:
            listed = manifest.entries()
            for name in sorted(seen - set(listed)
                               - {"manifest", "signature"}):
                problems.append("entry %s isn't in the manifest" % name)
            for name in sorted(set(listed) - seen):
                problems.append("the manifest lists %s, which the archive "
                                "doesn't have" % name)
            for name in sorted(set(listed) & seen):
                try:
                    data = archive.read(name)
                except zipfile.BadZipFile as error:
                    problems.append("entry %s can't be read: %s"
                                    % (name, error))
                    continue
                if sha256(data) != listed[name]:
                    problems.append("entry %s doesn't match its hash in "
                                    "the manifest" % name)

        if "signature" in seen:
            signature = archive.read("signature")
            if len(signature) != SIGNATURE_LENGTH:
                problems.append("the signature is %d bytes, not %d"
                                % (len(signature), SIGNATURE_LENGTH))
            else:
                signer = [k for k in keys if k.id == signature[:32]]
                if not signer:
                    problems.append("the signature is by key %s, which "
                                    "isn't trusted"
                                    % signature[:32].hex()[:16])
                else:
                    key = signer[0]
                    r = int.from_bytes(signature[32:64], "big")
                    s = int.from_bytes(signature[64:], "big")
                    if not verify(key.point, manifest_bytes, r, s):
                        problems.append("the signature doesn't verify")
                    elif (manifest is not None
                          and signing_problem(manifest.version, key.use)):
                        problems.append(signing_problem(manifest.version,
                                                        key.use))
    return problems, manifest


# ----------------------------------------------------------------------
# Signing a release (ADR 0077, section 7; #2242)

def _replace_stored(data, replacements):
    """Write each of REPLACEMENTS, a dictionary from an entry's name to its
    new bytes, over that entry's data in the zip archive DATA, a
    bytearray, with its CRC in its local header and in the central
    directory. Each entry must be stored, as write_package stores it, with
    its sizes in its local header (no data descriptor), and its new bytes
    as long as its old ones, so that nothing else in the archive moves and
    nothing is compressed again."""
    end = data.rfind(b"PK\x05\x06")
    if end < 0:
        raise ValueError("the archive has no end of central directory")
    count, _, at = struct.unpack_from("<HII", data, end + 10)
    done = set()
    for _ in range(count):
        if data[at:at + 4] != b"PK\x01\x02":
            raise ValueError("the central directory is damaged")
        flags, method = struct.unpack_from("<HH", data, at + 8)
        compressed, size = struct.unpack_from("<II", data, at + 20)
        name_length, extra_length, comment_length = \
            struct.unpack_from("<HHH", data, at + 28)
        local = struct.unpack_from("<I", data, at + 42)[0]
        name = bytes(data[at + 46:at + 46 + name_length]).decode("utf-8")
        if name in replacements:
            value = replacements[name]
            if (method != zipfile.ZIP_STORED or flags & 0x08
                    or compressed != size or size != len(value)):
                raise ValueError("the entry %s isn't stored as make-package "
                                 "stores it" % name)
            if data[local:local + 4] != b"PK\x03\x04":
                raise ValueError("the entry %s has no local header" % name)
            local_name, local_extra = struct.unpack_from("<HH", data,
                                                         local + 26)
            start = local + 30 + local_name + local_extra
            crc = binascii.crc32(value)
            data[start:start + size] = value
            struct.pack_into("<I", data, local + 14, crc)
            struct.pack_into("<I", data, at + 16, crc)
            done.add(name)
        at += 46 + name_length + extra_length + comment_length
    missing = set(replacements) - done
    if missing:
        raise ValueError("the central directory doesn't list "
                         + ", ".join(sorted(missing)))


def _whole_and_signed_by(data, signer):
    """Whether DATA is a package that is whole, every entry matching its
    manifest, and that the key whose id is SIGNER signed."""
    try:
        with zipfile.ZipFile(io.BytesIO(data)) as archive:
            if "signature" not in archive.namelist():
                return False
            if archive.read("signature")[:32] != signer:
                return False
        problems, _ = check_package(io.BytesIO(data), [])
    except Exception:  # anything that isn't a whole archive
        return False
    return all(p.startswith("the signature is by key") for p in problems)


def _resign(data, key):
    """The package DATA, with its signature replaced by one made by KEY,
    its manifest, and the names of the entries that changed. DATA must be
    whole: every entry matches the manifest, whoever signed it.

    A package archive in the package's library that the package's own
    signer signed, and that is whole, is signed again by KEY first, and
    its hash in the manifest changes with it (#2336): the test install's
    package holds the test packages that the self tests install, which a
    release signs with the release key. One that another key signed, or
    that doesn't match its manifest, is left as it is. Every entry that
    changes is stored, and keeps its length, so only those bytes and their
    CRCs change."""
    problems, manifest = check_package(io.BytesIO(data), [])
    problems = [p for p in problems
                if not p.startswith("the signature is by key")]
    if problems:
        raise ValueError("; ".join(problems))
    if signing_problem(manifest.version, key.use):
        raise ValueError(signing_problem(manifest.version, key.use))

    replacements = {}
    with zipfile.ZipFile(io.BytesIO(data)) as archive:
        infos = archive.infolist()
        if [i.filename for i in infos][-1:] != ["signature"]:
            raise ValueError("the signature isn't the archive's last entry")
        info = infos[-1]
        # write_package stores the signature, with its sizes in its local
        # header (no data descriptor), so its 96 bytes are in the file as
        # they are.
        if (info.compress_type != zipfile.ZIP_STORED
                or info.file_size != SIGNATURE_LENGTH
                or info.compress_size != SIGNATURE_LENGTH
                or info.flag_bits & 0x08):
            raise ValueError("the signature isn't stored as make-package "
                             "stores it")
        signer = archive.read("signature")[:32]
        manifest_bytes = archive.read("manifest")
        for inner in infos:
            name = inner.filename
            if not (name.startswith("library/") and name.endswith(".zip")):
                continue
            inner_data = archive.read(name)
            if not _whole_and_signed_by(inner_data, signer):
                continue
            try:
                signed, _, _ = _resign(inner_data, key)
            except ValueError as error:
                raise ValueError("%s: %s" % (name, error))
            replacements[name] = signed
            line = "file %s %s\n"
            old_line = (line % (name, sha256(inner_data))).encode("utf-8")
            new_line = (line % (name, sha256(signed))).encode("utf-8")
            if manifest_bytes.count(old_line) != 1:
                raise ValueError("the manifest has no line for " + name)
            manifest_bytes = manifest_bytes.replace(old_line, new_line)
    if replacements:
        replacements["manifest"] = manifest_bytes
    r, s = sign(key.private, manifest_bytes)
    replacements["signature"] = (key.id + r.to_bytes(32, "big")
                                 + s.to_bytes(32, "big"))
    result = bytearray(data)
    _replace_stored(result, replacements)
    return bytes(result), manifest, set(replacements)


def resign_package(path, output, key):
    """Write OUTPUT: the package PATH with its signature replaced by one
    made by KEY, a release key or, for a nightly version, a nightly key
    (#2087), and nothing else changed but the package archives in its
    library that its signer signed, which are signed again by KEY, with
    their hashes in the manifest (#2336). PATH must be whole: every entry
    matches the manifest, whoever signed it. The manifest that it returns
    is the package's.

    The archive is copied as it is, and only the signature's 96 bytes,
    those of the manifest and of the archives signed again, and their
    CRCs, in their local headers and in the central directory, are
    written: nothing is compressed again. A deflated entry made again
    comes out the same only with the same zlib, and the machine that holds
    the release key needn't have the build machine's: Python 3.14 on
    Windows has zlib-ng."""
    if key.private is None:
        raise ValueError("signing needs a private key")
    if key.use not in ("release", "nightly"):
        raise ValueError("an archive is signed again only with a release "
                         "or nightly key")
    with open(path, "rb") as f:
        data = f.read()
    signed, manifest, changed = _resign(data, key)
    with open(output, "wb") as f:
        f.write(signed)

    problems, _ = check_package(output, [key])
    if problems:
        raise ValueError("the signed package fails its check: "
                         + "; ".join(problems))
    with zipfile.ZipFile(path) as before, zipfile.ZipFile(output) as after:
        for old, new in zip(before.infolist(), after.infolist()):
            if (old.filename, old.compress_size, old.header_offset) \
                    != (new.filename, new.compress_size, new.header_offset) \
                    or (old.CRC != new.CRC and old.filename not in changed):
                raise ValueError("signing changed the entry "
                                 + old.filename)
    return manifest


def signed_again(path):
    """The package archives in the library of the package PATH that
    resign_package would sign again: those that its signer signed, and
    that are whole."""
    with zipfile.ZipFile(path) as archive:
        if "signature" not in archive.namelist():
            return []
        signer = archive.read("signature")[:32]
        return [info.filename for info in archive.infolist()
                if info.filename.startswith("library/")
                and info.filename.endswith(".zip")
                and _whole_and_signed_by(archive.read(info.filename),
                                         signer)]


def same_package(signed, built, keys):
    """Whether the archive SIGNED is the package that the archive BUILT
    is, signed again: the same manifest, but for the hashes of the package
    archives in its library that were signed again (#2336), each of them
    BUILT's, signed by one of KEYS. Each is a path or a file object."""
    with zipfile.ZipFile(signed) as a, zipfile.ZipFile(built) as b:
        signed_lines = a.read("manifest").split(b"\n")
        built_lines = b.read("manifest").split(b"\n")
        if len(signed_lines) != len(built_lines):
            return False
        for new, old in zip(signed_lines, built_lines):
            if new == old:
                continue
            new_fields = new.split(b" ")
            old_fields = old.split(b" ")
            if (len(new_fields) != 3 or new_fields[0] != b"file"
                    or new_fields[:2] != old_fields[:2]):
                return False
            name = new_fields[1].decode("utf-8")
            if not name.endswith(".zip"):
                return False
            inner_signed = io.BytesIO(a.read(name))
            inner_built = io.BytesIO(b.read(name))
            problems, _ = check_package(inner_signed, keys)
            if problems or not same_package(inner_signed, inner_built,
                                            keys):
                return False
    return True


# ----------------------------------------------------------------------
# The index (ADR 0077, section 7; #2388)
#
# A source publishes an index for each series and target, at
# <url>/<series>/<target>/index, with the archives beside it and
# index.signature, 96 bytes in the form of a package's signature, over
# the index's bytes. The index is ASCII text, each line ended by a line
# feed, its fields separated by one space:
#
#     format 1
#     source rose
#     series 0.7
#     target x86_64
#     sequence 12
#     published 2027-01-03T00:30:00Z
#     package <name> <version> <archive> <SHA-256 of the archive>
#     package <name> <version> <archive> <SHA-256> withdrawn <by> <reason>
#
# There is one package line for each version of each package, sorted by
# name and then by version, each once, so that one index has exactly one
# form. A version's archive is archive_name's, beside the index. A
# withdrawn version gives the version that replaces it, which the index
# lists in the same major, or "-" while there is none, and the reason,
# which is the rest of the line: printable ASCII, at most REASON_LENGTH
# bytes, not starting or ending with a space.
#
# Each package's version lines are followed by its about and keywords
# lines (#2421):
#
#     about <name> <summary>
#     keywords <name> <keyword>...
#
# the summary and the keywords, sorted, of the manifest of its newest
# version that isn't withdrawn, or of its newest if every version is:
# its describing version. They change only when that version does. An
# index made before #2421 has neither line for any package, and is read
# as before; an index has them for every package or for none.

INDEX_FORMAT = "1"
INDEX_HEADER = ("format", "source", "series", "target", "sequence",
                "published")
SOURCE_NAME = re.compile(r"[a-z][a-z0-9]*(?:-[a-z0-9]+)*\Z")
SOURCE_NAME_LENGTH = 32
PUBLISHED = re.compile(r"([0-9]{4})-([0-9]{2})-([0-9]{2})"
                       r"T([0-9]{2}):([0-9]{2}):([0-9]{2})Z\Z")
REASON_LENGTH = 200
NIGHTLY_DAYS = 30


def published_time(text):
    """The time that TEXT, a published line's value, gives, as a
    datetime, or None if it isn't one: a real UTC time from 1970 to 9999,
    to the second."""
    m = PUBLISHED.match(text)
    if not m:
        return None
    year, month, day, hour, minute, second = (int(g) for g in m.groups())
    if year < 1970:
        return None
    try:
        return datetime.datetime(year, month, day, hour, minute, second)
    except ValueError:
        return None


def published_text(when):
    """WHEN, a datetime in UTC, as a published line gives it."""
    return when.strftime("%Y-%m-%dT%H:%M:%SZ")


def check_reason(text):
    """Whether TEXT is a withdrawn version's reason."""
    return (0 < len(text) <= REASON_LENGTH
            and all(" " <= c <= "~" for c in text)
            and not text.startswith(" ") and not text.endswith(" "))


class Withdrawal:
    """Why a version is withdrawn, and the version that replaces it, or
    None while there is none."""

    def __init__(self, replacement, reason):
        self.replacement = replacement
        self.reason = reason

    def __eq__(self, other):
        return (isinstance(other, Withdrawal)
                and (self.replacement, self.reason)
                == (other.replacement, other.reason))


class Release:
    """What an index says of one version of a package."""

    def __init__(self, path, digest, withdrawn=None):
        self.path = path
        self.digest = digest
        self.withdrawn = withdrawn


class Index:
    """What an index says."""

    def __init__(self, source, series, target, sequence, published):
        self.source = source
        self.series = series
        self.target = target
        self.sequence = sequence      # an int
        self.published = published    # its text
        self.releases = {}            # (package, version) -> Release
        self.about = {}               # package -> (summary, keywords)

    def keys(self):
        """The versions that the index lists, (package, version), in the
        index's order."""
        return sorted(self.releases,
                      key=lambda k: (k[0], parse_version(k[1])))

    def packages(self):
        """The packages that the index lists, in the index's order."""
        return sorted({package for package, _ in self.releases})

    def describing_version(self, package):
        """The version whose manifest gives PACKAGE's about and keywords
        lines: its newest that isn't withdrawn, or its newest if every
        version is (#2421)."""
        versions = [v for p, v in self.keys() if p == package]
        listed = [v for v in versions
                  if self.releases[(package, v)].withdrawn is None]
        return (listed or versions)[-1]

    def line(self, key):
        package, version = key
        release = self.releases[key]
        text = " ".join(["package", package, version, release.path,
                         release.digest])
        if release.withdrawn is not None:
            text += " ".join(["", "withdrawn",
                              release.withdrawn.replacement or "-",
                              release.withdrawn.reason])
        return text

    def text(self):
        lines = ["format " + INDEX_FORMAT,
                 "source " + self.source,
                 "series " + self.series,
                 "target " + self.target,
                 "sequence " + str(self.sequence),
                 "published " + self.published]
        keys = self.keys()
        for number, key in enumerate(keys):
            lines.append(self.line(key))
            package = key[0]
            if package in self.about and (number + 1 == len(keys)
                                          or keys[number + 1][0] != package):
                summary, keywords = self.about[package]
                lines.append("about %s %s" % (package, summary))
                lines.append("keywords %s %s" % (package, " ".join(keywords)))
        return "".join(line + "\n" for line in lines)


def parse_index(data):
    """The index whose bytes are DATA, and a list of the problems found:
    if there are any, the index is None."""
    try:
        text = data.decode("ascii")
    except UnicodeDecodeError:
        return None, ["index: not ASCII"]
    if not text.endswith("\n"):
        return None, ["index: the last line has no line feed"]
    lines = text[:-1].split("\n")
    if len(lines) < len(INDEX_HEADER):
        return None, ["index: it needs the lines " + ", ".join(INDEX_HEADER)]

    header = {}
    for number, keyword in enumerate(INDEX_HEADER):
        fields = lines[number].split(" ")
        if len(fields) != 2 or fields[0] != keyword:
            return None, ["index: line %d: wanted '%s <value>', found '%s'"
                          % (number + 1, keyword, lines[number])]
        header[keyword] = fields[1]

    if header["format"] != INDEX_FORMAT:
        return None, ["index: format %s, not %s"
                      % (header["format"], INDEX_FORMAT)]
    if (not SOURCE_NAME.match(header["source"])
            or len(header["source"]) > SOURCE_NAME_LENGTH):
        return None, ["index: bad source name " + header["source"]]
    if not SERIES.match(header["series"]):
        return None, ["index: bad series " + header["series"]]
    if header["target"] not in TARGETS:
        return None, ["index: bad target " + header["target"]]
    if not NUMBER.match(header["sequence"]):
        return None, ["index: bad sequence number " + header["sequence"]]
    if published_time(header["published"]) is None:
        return None, ["index: bad published time " + header["published"]]

    index = Index(header["source"], header["series"], header["target"],
                  int(header["sequence"]), header["published"])
    last = None
    previous = None        # the kind of the line before
    previous_name = None   # and its package's name
    summary = None
    undescribed = []       # packages with no about line
    for number in range(len(INDEX_HEADER) + 1, len(lines) + 1):
        line = lines[number - 1]
        fields = line.split(" ")
        if fields[0] == "about":
            about = line.split(" ", 2)
            if (len(about) != 3 or not PACKAGE_NAME.match(about[1])
                    or summary_problem(about[2])):
                return None, ["index: line %d: wanted 'about <name> "
                              "<summary>', with a summary as a manifest "
                              "has it" % number]
            if previous != "package" or previous_name != about[1]:
                return None, ["index: line %d: an about line follows the "
                              "last version line of its package" % number]
            previous = "about"
            summary = about[2]
            continue
        if fields[0] == "keywords":
            words = fields[2:]
            if (len(fields) < 3 or not PACKAGE_NAME.match(fields[1])
                    or len(words) > MAX_KEYWORDS
                    or any(keyword_problem(w) for w in words)
                    or words != sorted(set(words))):
                return None, ["index: line %d: wanted 'keywords <name> "
                              "<keyword>...', from 1 to %d keywords as a "
                              "manifest has them, sorted, each once"
                              % (number, MAX_KEYWORDS)]
            if previous != "about" or previous_name != fields[1]:
                return None, ["index: line %d: a keywords line follows its "
                              "package's about line" % number]
            previous = "keywords"
            index.about[fields[1]] = (summary, tuple(words))
            continue
        if fields[0] != "package":
            return None, ["index: line %d: unknown line '%s'"
                          % (number, line)]
        if previous == "about":
            return None, ["index: line %d: wanted the keywords line of %s"
                          % (number, previous_name)]
        if (not (len(fields) == 5
                     or len(fields) >= 8 and fields[5] == "withdrawn")
                or not PACKAGE_NAME.match(fields[1])
                or parse_version(fields[2]) is None
                or not SHA256.match(fields[4])):
            return None, ["index: line %d: wanted 'package <name> <version> "
                          "<archive> <sha256> [withdrawn <version>|- "
                          "<reason>]'" % number]
        package, version = fields[1], fields[2]
        if fields[3] != archive_name(package, version):
            return None, ["index: line %d: the archive of %s %s is %s"
                          % (number, package, version,
                             archive_name(package, version))]
        withdrawn = None
        if len(fields) > 5:
            replacement = fields[6]
            reason = " ".join(fields[7:])
            if replacement == "-":
                replacement = None
            elif (parse_version(replacement) is None
                  or major_of(replacement) != major_of(version)
                  or replacement == version):
                return None, ["index: line %d: %s is replaced by a version "
                              "of its major other than itself"
                              % (number, version)]
            if not check_reason(reason):
                return None, ["index: line %d: a reason is printable, at "
                              "most %d bytes, and doesn't start or end "
                              "with a space" % (number, REASON_LENGTH)]
            withdrawn = Withdrawal(replacement, reason)
        key = (package, parse_version(version))
        if last is not None and key <= last:
            return None, ["index: line %d: package lines must be sorted by "
                          "name and version, each once" % number]
        if previous == "keywords" and previous_name == package:
            return None, ["index: line %d: the about and keywords lines of "
                          "%s follow its last version line"
                          % (number, package)]
        if previous == "package" and previous_name != package:
            undescribed.append(previous_name)
        last = key
        previous = "package"
        previous_name = package
        index.releases[(package, version)] = Release(fields[3], fields[4],
                                                     withdrawn)

    if previous == "about":
        return None, ["index: wanted the keywords line of %s"
                      % previous_name]
    if previous == "package":
        undescribed.append(previous_name)
    if index.about and undescribed:
        return None, ["index: %s has no about and keywords lines, which "
                      "every package has once one does" % undescribed[0]]

    for (package, version), release in index.releases.items():
        if (release.withdrawn is not None
                and release.withdrawn.replacement is not None
                and (package, release.withdrawn.replacement)
                not in index.releases):
            return None, ["index: %s %s is replaced by %s, which the index "
                          "doesn't list"
                          % (package, version, release.withdrawn.replacement)]

    # Two packages whose names differ but give one archive name, as
    # Foo.Bar and Foo_Bar, or Kilo and kilo, give foo-bar and kilo, would
    # share archives and exec's names (ADR 0077, section 9; #2341).
    folded = {}
    for package, _ in index.releases:
        name = archive_name(package, "")
        other = folded.setdefault(name, package)
        if other != package:
            return None, ["index: %s and %s would both be named %s"
                          % (other, package, name[:-5])]

    if index.text().encode("ascii") != data:
        # Not reached if the checks above are right.
        return None, ["index: not in its canonical form"]
    return index, []


def about_of(manifest):
    """The about and keywords lines' values, (summary, keywords), that
    MANIFEST gives its package (#2421)."""
    return manifest.summary, tuple(sorted(manifest.keywords))


def archive_about(path, digest):
    """about_of the manifest of the archive PATH, whose SHA-256 must be
    DIGEST, as an index gives it; ValueError if it isn't."""
    with open(path, "rb") as f:
        data = f.read()
    if sha256(data) != digest:
        raise ValueError(path + " doesn't match its hash")
    try:
        with zipfile.ZipFile(io.BytesIO(data)) as archive:
            manifest, problems = parse_manifest(archive.read("manifest"))
    except (zipfile.BadZipFile, KeyError) as error:
        raise ValueError("%s: %s" % (path, error))
    if problems:
        raise ValueError(path + ": " + "; ".join(problems))
    return about_of(manifest)


def sign_index(data, key):
    """index.signature for the index whose bytes are DATA, by KEY, a
    release or nightly key: never a test key."""
    if key.private is None:
        raise ValueError("signing needs a private key")
    if key.use == "test":
        raise ValueError("an index is signed by a release or nightly key, "
                         "never a test key")
    r, s = sign(key.private, data)
    return key.id + r.to_bytes(32, "big") + s.to_bytes(32, "big")


def index_signature_problem(data, signature, keys):
    """Why SIGNATURE isn't a signature of the index DATA by one of KEYS,
    or None if it is."""
    if len(signature) != SIGNATURE_LENGTH:
        return ("the index's signature is %d bytes, not %d"
                % (len(signature), SIGNATURE_LENGTH))
    signer = [k for k in keys if k.id == signature[:32]]
    if not signer:
        return ("the index is signed by key %s, which isn't trusted"
                % signature[:32].hex()[:16])
    r = int.from_bytes(signature[32:64], "big")
    s = int.from_bytes(signature[64:], "big")
    if not verify(signer[0].point, data, r, s):
        return "the index's signature doesn't verify"
    return None


def nightly_date(version):
    """The date of a nightly version, as YYYYMMDD."""
    return VERSION.match(version).group(4)[len("-dev."):]


def droppable(version, published):
    """Whether a source may drop VERSION from an index published at
    PUBLISHED, a datetime: only a nightly version, dated more than
    NIGHTLY_DAYS before it (rose-nightly; ADR 0077, section 7)."""
    if version_kind(version) != "nightly":
        return False
    cutoff = published.date() - datetime.timedelta(days=NIGHTLY_DAYS)
    return nightly_date(version) < cutoff.strftime("%Y%m%d")


def keeps_nightly(old, new, key):
    """Whether rose-nightly keeps KEY, (package, version), which OLD, an
    Index, lists, in NEW, the Index that follows it, however old KEY's
    version is: unless it was withdrawn in OLD, a package's newest
    version in a major stays until NEW lists a newer one in that major
    that isn't withdrawn. So a package that doesn't change stays, and a
    package leaves rose-nightly only once it is withdrawn (#2454)."""
    package, version = key
    if old.releases[key].withdrawn is not None:
        return False
    major = major_of(version)
    return not any(
        p == package and major_of(v) == major
        and parse_version(v) > parse_version(version)
        and release.withdrawn is None
        for (p, v), release in new.releases.items())


def index_change_problems(old, new):
    """The problems of NEW as the index that follows OLD, both Index:
    anything but adding versions and withdrawing them, with a sequence
    number exactly one higher. A withdrawn version keeps its reason, and
    its replacement once it has one; only a nightly version more than
    NIGHTLY_DAYS old is dropped, and never one that keeps_nightly keeps
    (#2454). A package's about and keywords lines
    change only with its describing version, and once an index has them,
    the next one has them too (#2421)."""
    problems = []
    for name in ("source", "series", "target"):
        if getattr(old, name) != getattr(new, name):
            problems.append("the index's %s changed from %s to %s"
                            % (name, getattr(old, name),
                               getattr(new, name)))
    if new.sequence != old.sequence + 1:
        problems.append("the sequence number is %d, not %d"
                        % (new.sequence, old.sequence + 1))
    if new.published < old.published:
        problems.append("the index was published at %s, before the last "
                        "one, %s" % (new.published, old.published))
    when = published_time(new.published)
    for key in old.keys():
        package, version = key
        before = old.releases[key]
        after = new.releases.get(key)
        if after is None:
            if not droppable(version, when):
                problems.append("%s %s is dropped" % key)
            elif keeps_nightly(old, new, key):
                problems.append("%s %s is dropped, but it is the newest "
                                "of its major" % key)
            continue
        if (after.path, after.digest) != (before.path, before.digest):
            problems.append("%s %s names other bytes" % key)
        if before.withdrawn is not None:
            if after.withdrawn is None:
                problems.append("%s %s is no longer withdrawn" % key)
            elif (after.withdrawn.reason != before.withdrawn.reason
                  or (before.withdrawn.replacement is not None
                      and after.withdrawn != before.withdrawn)):
                problems.append("%s %s is withdrawn otherwise" % key)
    if old.about and new.releases and not new.about:
        problems.append("the index has no about and keywords lines, which "
                        "the last one has")
    for package in sorted(set(old.about) & set(new.about)):
        if (old.about[package] != new.about[package]
                and old.describing_version(package)
                == new.describing_version(package)):
            problems.append("the about and keywords lines of %s changed, "
                            "but not the version they come from, %s"
                            % (package, new.describing_version(package)))
    return problems
