"""The package format of ADR 0077, section 1, for the host tools:
make-package, make-package-key, check-package and test-packages load
this file.

A package is a zip archive (ADR 0074) of

    manifest              what the package is and what it installs
    bin/<command>         each command's executable
    bin/<command>.caps    its caps file, if it asks for caps (#2117)
    library/...           the package's files
    signature             a signature of the manifest

The manifest is text: UTF-8, one entry to a line, each line ended by a
line feed, its fields separated by one space. Its lines come in this
order, and each kind of line after the first seven is sorted, so that one
package has exactly one manifest:

    format 1
    package Language.Leander
    version 0.1.0
    state 0
    series 0.6
    level 1427
    target i686
    command <name> <SHA-256 of bin/<name>> [<SHA-256 of bin/<name>.caps>]
    file library/<path> <SHA-256>
    needs <package> <major> <lowest version>

A command's line gives its caps file's hash only if the package has one:
a command with no caps file asks for no caps.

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
import fnmatch
import hashlib
import hmac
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
USES = ("test", "release")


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
    """A new key for USE, test or release."""
    if use not in USES:
        raise ValueError("a key's use is test or release")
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
        raise ValueError(path + ": a key's use is test or release")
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

VERSION = re.compile(
    r"(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)"
    r"(-rc[1-9][0-9]*|-dev)?\Z")


def parse_version(text):
    """TEXT as a tuple that sorts as versions do: a -dev build before a
    release candidate, which is before its release. None if it isn't a
    version."""
    m = VERSION.match(text)
    if not m:
        return None
    major, minor, patch = (int(m.group(i)) for i in (1, 2, 3))
    suffix = m.group(4)
    if suffix is None:
        rank = (2, 0)
    elif suffix == "-dev":
        rank = (0, 0)
    else:
        rank = (1, int(suffix[3:]))
    return (major, minor, patch) + rank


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

    def __init__(self, package, version, state, series, level, target):
        self.package = package
        self.version = version
        self.state = state
        self.series = series
        self.level = level
        self.target = target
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
                 "target " + self.target]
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

    order = {"command": 0, "file": 1, "needs": 2}
    last_kind = 0
    last_key = None
    for index in range(len(HEADER), len(lines)):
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

        if kind == "command":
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
    if manifest.version.endswith("-dev") and key.use != "test":
        raise ValueError("a -dev version is signed only with a test key")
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
                          and manifest.version.endswith("-dev")
                          and key.use != "test"):
                        problems.append("a -dev version is signed by a "
                                        "release key")
    return problems, manifest


# ----------------------------------------------------------------------
# Signing a release (ADR 0077, section 7; #2242)

def resign_package(path, output, key):
    """Write OUTPUT: the package PATH with its signature replaced by one
    made by KEY, a release key, and nothing else changed. PATH must be
    whole: every entry matches the manifest, whoever signed it. The
    manifest that it returns is the package's.

    The archive is copied as it is, and only the signature's 96 bytes and
    its CRC, in its local header and in the central directory, are
    written: nothing is compressed again. A deflated entry made again
    comes out the same only with the same zlib, and the machine that holds
    the release key needn't have the build machine's: Python 3.14 on
    Windows has zlib-ng."""
    if key.private is None:
        raise ValueError("signing needs a private key")
    if key.use != "release":
        raise ValueError("a release is signed only with a release key")
    problems, manifest = check_package(path, [])
    problems = [p for p in problems
                if not p.startswith("the signature is by key")]
    if problems:
        raise ValueError("; ".join(problems))
    if manifest.version.endswith("-dev"):
        raise ValueError("a -dev version is signed only with a test key")

    with zipfile.ZipFile(path) as archive:
        infos = archive.infolist()
        if [i.filename for i in infos][-1:] != ["signature"]:
            raise ValueError("the signature isn't the archive's last entry")
        info = infos[-1]
        manifest_bytes = archive.read("manifest")
    # write_package stores the signature, with its sizes in its local
    # header (no data descriptor), so its 96 bytes are in the file as
    # they are.
    if (info.compress_type != zipfile.ZIP_STORED
            or info.file_size != SIGNATURE_LENGTH
            or info.compress_size != SIGNATURE_LENGTH
            or info.flag_bits & 0x08):
        raise ValueError("the signature isn't stored as make-package "
                         "stores it")
    r, s = sign(key.private, manifest_bytes)
    signature = key.id + r.to_bytes(32, "big") + s.to_bytes(32, "big")
    crc = binascii.crc32(signature)

    with open(path, "rb") as f:
        data = bytearray(f.read())
    local = info.header_offset
    if data[local:local + 4] != b"PK\x03\x04":
        raise ValueError("the signature has no local header")
    name_length, extra_length = struct.unpack_from("<HH", data, local + 26)
    start = local + 30 + name_length + extra_length
    data[start:start + SIGNATURE_LENGTH] = signature
    struct.pack_into("<I", data, local + 14, crc)

    end = data.rfind(b"PK\x05\x06")
    if end < 0:
        raise ValueError("the archive has no end of central directory")
    count, _, directory = struct.unpack_from("<HII", data, end + 10)
    at = directory
    found = False
    for _ in range(count):
        if data[at:at + 4] != b"PK\x01\x02":
            raise ValueError("the central directory is damaged")
        name_length, extra_length, comment_length = \
            struct.unpack_from("<HHH", data, at + 28)
        if struct.unpack_from("<I", data, at + 42)[0] == local:
            struct.pack_into("<I", data, at + 16, crc)
            found = True
        at += 46 + name_length + extra_length + comment_length
    if not found:
        raise ValueError("the central directory doesn't list the signature")
    with open(output, "wb") as f:
        f.write(data)

    problems, _ = check_package(output, [key])
    if problems:
        raise ValueError("the signed package fails its check: "
                         + "; ".join(problems))
    with zipfile.ZipFile(path) as before, zipfile.ZipFile(output) as after:
        for old, new in zip(before.infolist(), after.infolist()):
            if old.filename == "signature":
                continue
            if (old.filename, old.CRC, old.compress_size, old.header_offset) \
                    != (new.filename, new.CRC, new.compress_size,
                        new.header_offset):
                raise ValueError("signing changed the entry "
                                 + old.filename)
    return manifest
