#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reproducible Linux packaging and repository metadata for jvm-ghc and ghcd.

Builds deterministic Debian and RPM packaging artefacts plus APT/YUM
repository indexes, and audits them with ``--verify``:

- Debian ``.deb`` archives (``ar`` format: ``debian-binary``,
  ``control.tar.gz`` with ``control`` + ``md5sums``, ``data.tar.gz``),
  with a pinned Temurin/glibc ``Depends`` line and a ``ghcd`` systemd user
  unit at ``usr/lib/systemd/user/ghcd.service``.
- APT ``Packages`` + ``Release`` digest indexes (per Debian architecture).
- RPM ``.spec`` files and deterministic minimal RPM packages plus YUM
  repository metadata (``primary.xml`` / ``repomd.xml``) for ``x86_64``
  and ``aarch64``.
- A top-level ``SHA256SUMS`` signature manifest covering every emitted
  repository file (per-file SHA-256 digests). ``--verify`` treats any
  unlisted file as *unsigned* and refuses it, and any listed-but-mismatched
  digest as tampering.
- Optional ``--require-tarballs`` wiring atop the real relocatable Linux
  archives from ``scripts/build_relocatable_archive.py``: the
  ``x86_64-linux-gnu`` (``linux-x86_64``) and ``aarch64-linux-gnu``
  (``linux-arm64``) tarballs are located in ``--relocatable-dir``,
  re-verified with ``verify_archive``, and their digests are pinned in
  ``relocatable-sources.txt``. Any missing, corrupt, or digest-mismatched
  tarball fails the build closed before any repository file is written.
- ``--verify`` audits FHS ``/usr/...`` install paths, the non-root ``ghcd``
  systemd user unit (``ExecStart=/usr/bin/ghcd --daemon``,
  ``Restart=on-failure``, ``NoNewPrivileges=yes``), valid dependency
  constraints, and exact SHA-256 manifest consistency. Any violation fails
  closed with a non-zero exit status.

Everything is byte-reproducible: fixed ``EPOCH_MTIME`` timestamps,
uid/gid ``0``, empty user/group names, sorted member order, and no
wall-clock dates (the ``Release``/``repomd`` timestamps are fixed). Only
the Python standard library is used.

Usage::

    python3 scripts/build_linux_pkg_repos.py --out dist/linux --version 0.1.0
    python3 scripts/build_linux_pkg_repos.py --out dist/linux --version 0.1.0 --verify
"""

from __future__ import annotations

import argparse
import gzip
import hashlib
import io
import re
import struct
import sys
import tarfile
from pathlib import Path

EPOCH_MTIME = 0
RELEASE = "1"
MAINTAINER = "Moritz Angermann <moritz@zw3rk.com>"

PACKAGES = ("jvm-ghc", "ghcd")
RPM_ARCHES = ("x86_64", "aarch64")
DEB_ARCH_OF = {"x86_64": "amd64", "aarch64": "arm64"}
RPM_ARCH_OF_DEB = {"amd64": "x86_64", "arm64": "aarch64"}

TEMURIN_DEPENDS = "temurin-25-jdk (>= 25.0.0)"
LIBC_DEPENDS = "libc6 (>= 2.34)"

# GHC target triples and relocatable-archive target names for the two Linux
# architectures served by these repositories. The ``.deb``/``.rpm``
# repositories are built *atop* the real relocatable archives produced by
# ``scripts/build_relocatable_archive.py``: ``x86_64-linux-gnu`` ships in the
# ``linux-x86_64`` tarball and ``aarch64-linux-gnu`` in ``linux-arm64``.
LINUX_TARGET_TRIPLE_OF = {"x86_64": "x86_64-linux-gnu", "aarch64": "aarch64-linux-gnu"}
RELOCATABLE_TARGET_OF = {"x86_64": "linux-x86_64", "aarch64": "linux-arm64"}
RPM_TEMURIN_REQUIRE = ("temurin-25-jdk", 12, "25")
RPM_GLIBC_REQUIRE = ("glibc", 12, "2.34")

VERSION_RE = re.compile(r"^\d+\.\d+\.\d+(?:[-+~.][A-Za-z0-9.+~:-]+)?$")
UNIT_PATH = "usr/lib/systemd/user/ghcd.service"
UNIT_EXEC_START = "ExecStart=/usr/bin/ghcd --daemon"


def check_version(version: str) -> str:
    """Return ``version`` when it is a well-formed release version.

    Fails closed with ``ValueError`` on malformed input (empty strings,
    whitespace, path separators, or non-numeric leading components).
    """
    if not isinstance(version, str) or not VERSION_RE.match(version):
        raise ValueError("malformed version: %r" % (version,))
    if "/" in version or "\\" in version or version != version.strip():
        raise ValueError("malformed version: %r" % (version,))
    return version


def check_rpm_arch(arch: str) -> str:
    """Return ``arch`` when it is a supported RPM architecture."""
    if arch not in RPM_ARCHES:
        raise ValueError(
            "malformed arch %r: expected one of %s" % (arch, "/".join(RPM_ARCHES))
        )
    return arch


def unit_text() -> str:
    """Content of the ``ghcd`` systemd user unit (non-root, hardened)."""
    return """[Unit]
Description=ghcd Haskell compiler daemon (user service)
After=default.target

[Service]
Type=simple
ExecStart=/usr/bin/ghcd --daemon
Restart=on-failure
RestartSec=5
NoNewPrivileges=yes
ProtectSystem=strict
ProtectHome=read-only
PrivateTmp=yes

[Install]
WantedBy=default.target
"""


def launcher_text(package: str) -> str:
    """Deterministic ``/usr/bin`` launcher stub for ``package``."""
    return (
        "#!/bin/sh\n"
        "# %s launcher (packaging payload; runtime ships separately).\n" % package
        + 'exec java -jar /usr/share/%s/app.jar "$@"\n' % package
    )


def copyright_text(package: str, version: str) -> str:
    return (
        "Package: %s\nVersion: %s\n"
        "License: Apache-2.0, (c) 2026 Moritz Angermann, zw3rk pte. ltd.\n"
        % (package, version)
    )


def payload_files(package: str, version: str) -> list[tuple[str, int, bytes]]:
    """Install-tree payload as ``(path, mode, bytes)`` triples.

    Every path lives under ``usr/...`` (FHS ``/usr/...`` install paths);
    nothing may reference the filesystem root, ``tmp``, or home areas.
    """
    files: list[tuple[str, int, bytes]] = [
        ("usr/bin/%s" % package, 0o755, launcher_text(package).encode()),
        (
            "usr/share/doc/%s/copyright" % package,
            0o644,
            copyright_text(package, version).encode(),
        ),
    ]
    if package == "ghcd":
        files.append((UNIT_PATH, 0o644, unit_text().encode()))
    return sorted(files)


def control_text(package: str, version: str, deb_arch: str) -> str:
    """Debian ``control`` file with pinned Temurin/glibc dependencies."""
    return (
        "Package: %s\n"
        "Version: %s\n"
        "Section: devel\n"
        "Priority: optional\n"
        "Architecture: %s\n"
        "Maintainer: %s\n"
        "Depends: %s, %s\n"
        "Description: %s\n"
        " %s compiler toolchain targeting the JVM (reproducible package).\n"
        % (
            package,
            version,
            deb_arch,
            MAINTAINER,
            TEMURIN_DEPENDS,
            LIBC_DEPENDS,
            package,
            package,
        )
    )


def md5sums_text(files: list[tuple[str, int, bytes]]) -> str:
    """Debian ``md5sums`` content for data payload ``files``."""
    lines = []
    for path, _mode, data in sorted(files):
        lines.append("%s  %s" % (hashlib.md5(data).hexdigest(), path))
    return "".join(line + "\n" for line in lines) if lines else ""


def make_tar_gz(members: list[tuple[str, int, bytes]]) -> bytes:
    """Deterministic ``tar.gz`` from ``(name, mode, bytes)`` members.

    Sorted names, fixed mtime/uid/gid, empty user/group names. Directory
    entries for every parent are synthesized with mode ``0o755``.
    """
    names = sorted({name for name, _mode, _data in members})
    by_name = {name: (mode, data) for name, mode, data in members}
    dirs: set[str] = set()
    for name in names:
        parent = name.rpartition("/")[0]
        while parent:
            dirs.add(parent)
            parent = parent.rpartition("/")[0]
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w", format=tarfile.PAX_FORMAT) as tar:
        for dirname in sorted(dirs):
            info = tarfile.TarInfo("./" + dirname)
            info.type = tarfile.DIRTYPE
            info.mode = 0o755
            info.mtime = EPOCH_MTIME
            info.uid = 0
            info.gid = 0
            info.uname = ""
            info.gname = ""
            tar.addfile(info)
        for name in names:
            mode, data = by_name[name]
            info = tarfile.TarInfo("./" + name)
            info.type = tarfile.REGTYPE
            info.mode = mode
            info.size = len(data)
            info.mtime = EPOCH_MTIME
            info.uid = 0
            info.gid = 0
            info.uname = ""
            info.gname = ""
            tar.addfile(info, io.BytesIO(data))
    return gzip.compress(buf.getvalue(), compresslevel=9, mtime=EPOCH_MTIME)


def read_tar_gz(blob: bytes) -> list[tuple[str, int, bytes]]:
    """Parse ``make_tar_gz`` output back into ``(name, mode, bytes)``."""
    out: list[tuple[str, int, bytes]] = []
    with tarfile.open(fileobj=io.BytesIO(gzip.decompress(blob)), mode="r") as tar:
        for info in tar:
            if not info.isfile():
                continue
            handle = tar.extractfile(info)
            assert handle is not None
            out.append((info.name, info.mode & 0o7777, handle.read()))
    return out


def make_ar(members: list[tuple[str, bytes]]) -> bytes:
    """Deterministic BSD ``ar`` archive from ``(name, bytes)`` members."""
    out = bytearray(b"!<arch>\n")
    for name, data in members:
        raw = name.encode("ascii")
        if len(raw) > 15:
            raise ValueError("ar member name too long: %r" % name)
        header = (
            raw.ljust(16)
            + b"0           "
            + b"0     "
            + b"0     "
            + b"100644  "
            + ("%d" % len(data)).encode("ascii").ljust(10)
            + b"`\n"
        )
        assert len(header) == 60
        # Single-pass appends: extend the bytearray in place instead of
        # building quadratic temporary concatenations per member.
        out += header
        out += data
        if len(data) % 2:
            out += b"\n"
    return bytes(out)


def read_ar(blob: bytes) -> list[tuple[str, bytes]]:
    """Parse a BSD ``ar`` archive back into ``(name, bytes)`` members."""
    if not blob.startswith(b"!<arch>\n"):
        raise ValueError("not an ar archive: bad magic")
    out: list[tuple[str, bytes]] = []
    pos = 8
    while pos < len(blob):
        header = blob[pos : pos + 60]
        if len(header) < 60:
            raise ValueError("truncated ar member header")
        if header[58:60] != b"`\n":
            raise ValueError("corrupt ar member header magic")
        name = header[0:16].decode("ascii").rstrip()
        if name.endswith("/"):
            name = name[:-1].rstrip()
        size = int(header[48:58].decode("ascii").strip())
        pos += 60
        out.append((name, blob[pos : pos + size]))
        pos += size + (size % 2)
    return out


def build_deb_bytes(package: str, version: str, rpm_arch: str) -> bytes:
    """Deterministic Debian ``.deb`` archive bytes.

    Fails closed with ``ValueError`` on malformed version/arch input.
    """
    check_version(version)
    check_rpm_arch(rpm_arch)
    if package not in PACKAGES:
        raise ValueError("unknown package: %r" % (package,))
    deb_arch = DEB_ARCH_OF[rpm_arch]
    files = payload_files(package, version)
    control_blob = make_tar_gz(
        [
            ("control", 0o644, control_text(package, version, deb_arch).encode()),
            ("md5sums", 0o644, md5sums_text(files).encode()),
        ]
    )
    data_blob = make_tar_gz(files)
    return make_ar(
        [
            ("debian-binary", b"2.0\n"),
            ("control.tar.gz", control_blob),
            ("data.tar.gz", data_blob),
        ]
    )


def deb_filename(package: str, version: str, rpm_arch: str) -> str:
    return "%s_%s_%s.deb" % (package, version, DEB_ARCH_OF[check_rpm_arch(rpm_arch)])


def build_cpio_newc(files: list[tuple[str, int, bytes]]) -> bytes:
    """Deterministic ``newc`` cpio archive from ``(path, mode, bytes)``."""
    ordered = sorted(files)
    dirs: set[str] = set()
    for path, _mode, _data in ordered:
        parent = path.rpartition("/")[0]
        while parent:
            dirs.add(parent)
            parent = parent.rpartition("/")[0]
    buf = bytearray()
    ino = 1

    def entry(name: str, mode: int, data: bytes) -> None:
        nonlocal buf, ino
        raw = name.encode("utf-8") + b"\x00"
        header = ("070701%08x%08x%08x%08x%08x%08x%08x%08x%08x%08x%08x%08x%08x" % (
            ino,
            mode,
            0,
            0,
            1,
            EPOCH_MTIME,
            len(data),
            0,
            0,
            0,
            0,
            len(raw),
            0,
        )).encode("ascii")
        ino += 1
        # Single-pass appends into the shared bytearray: no per-entry
        # temporary copies, identical archive bytes.
        buf += header
        buf += raw
        buf += b"\x00" * ((-len(raw)) % 4)
        buf += data
        buf += b"\x00" * ((-len(data)) % 4)

    for dirname in sorted(dirs):
        entry(dirname, 0o040755, b"")
    for path, mode, data in ordered:
        entry(path, 0o100000 | mode, data)
    entry("TRAILER!!!", 0, b"")
    return bytes(buf)


def read_cpio_newc(blob: bytes) -> list[tuple[str, int, bytes]]:
    """Parse a ``newc`` cpio archive back into ``(path, mode, bytes)``."""
    out: list[tuple[str, int, bytes]] = []
    pos = 0
    while True:
        if blob[pos : pos + 6] != b"070701":
            raise ValueError("corrupt cpio entry magic at offset %d" % pos)
        fields = [int(blob[pos + 6 + i * 8 : pos + 14 + i * 8], 16) for i in range(13)]
        _ino, mode, _uid, _gid, _nlink, _mtime, filesize = fields[:7]
        namesize = fields[11]
        pos += 110
        name = blob[pos : pos + namesize].rstrip(b"\x00").decode("utf-8")
        pos += namesize + ((-namesize) % 4)
        data = blob[pos : pos + filesize]
        if len(data) < filesize:
            raise ValueError("truncated cpio file data")
        pos += filesize + ((-filesize) % 4)
        if name == "TRAILER!!!":
            break
        if mode & 0o170000 == 0o100000:
            out.append((name, mode & 0o7777, data))
    return out


RPM_TYPE_NULL = 0
RPM_TYPE_CHAR = 1
RPM_TYPE_INT16 = 3
RPM_TYPE_INT32 = 4
RPM_TYPE_STRING = 6
RPM_TYPE_BIN = 7
RPM_TYPE_STRING_ARRAY = 8

TAG_NAME = 1000
TAG_VERSION = 1001
TAG_RELEASE = 1002
TAG_SUMMARY = 1004
TAG_DESCRIPTION = 1005
TAG_SIZE = 1009
TAG_ARCH = 1022
TAG_OS = 1023
TAG_FILEDIGESTS = 1035
TAG_REQUIREFLAGS = 1048
TAG_REQUIRENAME = 1049
TAG_REQUIREVERSION = 1050
TAG_BASENAMES = 1117
TAG_DIRNAMES = 1118
TAG_DIRINDEXES = 1119
TAG_PAYLOADFORMAT = 1124
TAG_PAYLOADCOMPRESSOR = 1125
TAG_FILEDIGESTALGO = 5011
SIGTAG_SIZE = 1000
SIGTAG_PAYLOADSIZE = 1007
SIGTAG_SHA256 = 269


def _rpm_record(entries: list[tuple[int, int, bytes, int]]) -> bytes:
    """Encode one RPM header record from ``(tag, type, data, count)``."""
    store = bytearray()
    index = bytearray()
    for tag, typ, data, count in entries:
        align = 1
        if typ == RPM_TYPE_INT32:
            align = 4
        elif typ == RPM_TYPE_INT16:
            align = 2
        pad = (-len(store)) % align
        store += b"\x00" * pad
        offset = len(store)
        store += data
        index += struct.pack(">IIII", tag, typ, offset, count)
    return (
        b"\x8e\xad\xe8\x01\x00\x00\x00\x00"
        + struct.pack(">II", len(entries), len(store))
        + bytes(index)
        + bytes(store)
    )


def _rpm_string(value: str) -> bytes:
    return value.encode("utf-8") + b"\x00"


def _rpm_string_array(values: list[str]) -> bytes:
    return b"".join(_rpm_string(v) for v in values)


def rpm_header_data(package: str, version: str, arch: str,
                    payload_size: int, files: list[tuple[str, int, bytes]],
                    ) -> bytes:
    """Deterministic main RPM header record for ``package``/``version``."""
    basenames: list[str] = []
    dirnames: list[str] = []
    dir_index: dict[str, int] = {}
    dirindexes: list[int] = []
    digests: list[str] = []
    for path, _mode, data in sorted(files):
        parent, _, base = path.rpartition("/")
        dirname = parent + "/" if parent else ""
        if dirname not in dir_index:
            dir_index[dirname] = len(dirnames)
            dirnames.append(dirname)
        basenames.append(base)
        dirindexes.append(dir_index[dirname])
        digests.append(hashlib.sha256(data).hexdigest())
    names = [RPM_TEMURIN_REQUIRE[0], RPM_GLIBC_REQUIRE[0]]
    flags = [RPM_TEMURIN_REQUIRE[1], RPM_GLIBC_REQUIRE[1]]
    versions = [RPM_TEMURIN_REQUIRE[2], RPM_GLIBC_REQUIRE[2]]
    description = "%s compiler toolchain targeting the JVM." % package
    return _rpm_record(
        [
            (TAG_NAME, RPM_TYPE_STRING, _rpm_string(package), 1),
            (TAG_VERSION, RPM_TYPE_STRING, _rpm_string(version), 1),
            (TAG_RELEASE, RPM_TYPE_STRING, _rpm_string(RELEASE), 1),
            (TAG_SUMMARY, RPM_TYPE_STRING, _rpm_string(description), 1),
            (TAG_DESCRIPTION, RPM_TYPE_STRING, _rpm_string(description), 1),
            (TAG_SIZE, RPM_TYPE_INT32, struct.pack(">I", payload_size), 1),
            (TAG_ARCH, RPM_TYPE_STRING, _rpm_string(arch), 1),
            (TAG_OS, RPM_TYPE_STRING, _rpm_string("linux"), 1),
            (
                TAG_REQUIREFLAGS,
                RPM_TYPE_INT32,
                struct.pack(">%dI" % len(flags), *flags),
                len(flags),
            ),
            (TAG_REQUIRENAME, RPM_TYPE_STRING_ARRAY, _rpm_string_array(names), len(names)),
            (
                TAG_REQUIREVERSION,
                RPM_TYPE_STRING_ARRAY,
                _rpm_string_array(versions),
                len(versions),
            ),
            (
                TAG_BASENAMES,
                RPM_TYPE_STRING_ARRAY,
                _rpm_string_array(basenames),
                len(basenames),
            ),
            (
                TAG_DIRNAMES,
                RPM_TYPE_STRING_ARRAY,
                _rpm_string_array(dirnames),
                len(dirnames),
            ),
            (
                TAG_DIRINDEXES,
                RPM_TYPE_INT32,
                struct.pack(">%dI" % len(dirindexes), *dirindexes),
                len(dirindexes),
            ),
            (
                TAG_FILEDIGESTS,
                RPM_TYPE_STRING_ARRAY,
                _rpm_string_array(digests),
                len(digests),
            ),
            (TAG_FILEDIGESTALGO, RPM_TYPE_INT32, struct.pack(">I", 8), 1),
            (TAG_PAYLOADFORMAT, RPM_TYPE_STRING, _rpm_string("cpio"), 1),
            (TAG_PAYLOADCOMPRESSOR, RPM_TYPE_STRING, _rpm_string("gzip"), 1),
        ]
    )


def build_rpm_bytes(package: str, version: str, arch: str) -> bytes:
    """Deterministic minimal RPM package bytes (lead + headers + payload).

    Fails closed with ``ValueError`` on malformed version/arch input or an
    unknown package name.
    """
    check_version(version)
    check_rpm_arch(arch)
    if package not in PACKAGES:
        raise ValueError("unknown package: %r" % (package,))
    files = payload_files(package, version)
    payload = gzip.compress(
        build_cpio_newc(files), compresslevel=9, mtime=EPOCH_MTIME
    )
    header = rpm_header_data(package, version, arch, len(payload), files)
    signature = _rpm_record(
        [
            (
                SIGTAG_SIZE,
                RPM_TYPE_INT32,
                struct.pack(">I", len(header) + len(payload)),
                1,
            ),
            (
                SIGTAG_PAYLOADSIZE,
                RPM_TYPE_INT32,
                struct.pack(">I", len(payload)),
                1,
            ),
            (
                SIGTAG_SHA256,
                RPM_TYPE_STRING,
                _rpm_string(hashlib.sha256(header).hexdigest()),
                1,
            ),
        ]
    )
    signature += b"\x00" * ((-len(signature)) % 8)
    lead = struct.pack(
        ">4sBBHH66sHH16s",
        b"\xed\xab\xee\xdb",
        3,
        0,
        0,
        0,
        package.encode("ascii") + b"\x00" * (66 - len(package)),
        1,
        5,
        b"\x00" * 16,
    )
    return lead + signature + header + payload


def rpm_filename(package: str, version: str, arch: str) -> str:
    check_rpm_arch(arch)
    return "%s-%s-%s.%s.rpm" % (package, check_version(version), RELEASE, arch)


def parse_rpm_header(record: bytes) -> tuple[dict[int, tuple[int, int, bytes]], int]:
    """Parse one RPM header record into ``{tag: (type, count, data)}``."""
    if record[:3] != b"\x8e\xad\xe8" or record[3] != 1:
        raise ValueError("corrupt rpm header magic/version")
    nindex, hsize = struct.unpack(">II", record[8:16])
    table: dict[int, tuple[int, int, bytes]] = {}
    for i in range(nindex):
        tag, typ, offset, count = struct.unpack(">IIII", record[16 + i * 16 : 32 + i * 16])
        if typ in (RPM_TYPE_STRING, RPM_TYPE_STRING_ARRAY, RPM_TYPE_BIN):
            end = offset
            if typ == RPM_TYPE_STRING:
                end = record.index(b"\x00", 16 + nindex * 16 + offset) - (16 + nindex * 16) + 1
                data = record[16 + nindex * 16 + offset : 16 + nindex * 16 + end]
            elif typ == RPM_TYPE_STRING_ARRAY:
                base = 16 + nindex * 16 + offset
                pos = base
                for _ in range(count):
                    pos = record.index(b"\x00", pos) + 1
                data = record[base:pos]
            else:
                data = record[16 + nindex * 16 + offset : 16 + nindex * 16 + offset + count]
        elif typ == RPM_TYPE_INT32:
            data = record[16 + nindex * 16 + offset : 16 + nindex * 16 + offset + 4 * count]
        elif typ == RPM_TYPE_INT16:
            data = record[16 + nindex * 16 + offset : 16 + nindex * 16 + offset + 2 * count]
        else:
            data = record[16 + nindex * 16 + offset : 16 + nindex * 16 + offset + count]
        table[tag] = (typ, count, bytes(data))
    total = 16 + nindex * 16 + hsize
    return table, total


def read_rpm(blob: bytes) -> tuple[dict[int, tuple[int, int, bytes]], bytes, bytes]:
    """Split RPM bytes into ``(header_table, header_record, payload_gzip)``."""
    if len(blob) < 96 or blob[:4] != b"\xed\xab\xee\xdb":
        raise ValueError("not an rpm package: bad lead magic")
    pos = 96
    _sig, sig_len = parse_rpm_header(blob[pos:])
    pos += sig_len + ((-sig_len) % 8)
    header_table, header_len = parse_rpm_header(blob[pos:])
    header_record = blob[pos : pos + header_len]
    payload = blob[pos + header_len :]
    return header_table, header_record, payload


def rpm_string(table: dict[int, tuple[int, int, bytes]], tag: int) -> str:
    _typ, _count, data = table[tag]
    return data.rstrip(b"\x00").decode("utf-8")


def rpm_string_array(table: dict[int, tuple[int, int, bytes]], tag: int) -> list[str]:
    _typ, _count, data = table[tag]
    return [part.decode("utf-8") for part in data.split(b"\x00") if part]


def rpm_int32_array(table: dict[int, tuple[int, int, bytes]], tag: int) -> list[int]:
    _typ, count, data = table[tag]
    return list(struct.unpack(">%dI" % count, data))


def spec_text(package: str, version: str, arch: str) -> str:
    """RPM ``.spec`` file with pinned Temurin/glibc requirements."""
    check_version(version)
    check_rpm_arch(arch)
    lines = [
        "Name: %s" % package,
        "Version: %s" % version,
        "Release: %s" % RELEASE,
        "Summary: %s compiler toolchain targeting the JVM" % package,
        "License: Apache-2.0",
        "BuildArch: %s" % arch,
        "Requires: %s >= %s" % (RPM_TEMURIN_REQUIRE[0], RPM_TEMURIN_REQUIRE[2]),
        "Requires: %s >= %s" % (RPM_GLIBC_REQUIRE[0], RPM_GLIBC_REQUIRE[2]),
        "",
        "%description",
        "%s compiler toolchain targeting the JVM (reproducible package)." % package,
        "",
        "%files",
    ]
    for path, _mode, _data in payload_files(package, version):
        lines.append("/" + path)
    lines.append("")
    return "".join(line + "\n" for line in lines)


def packages_entry(package: str, version: str, rpm_arch: str,
                    filename: str, size: int, sha256: str) -> str:
    """One APT ``Packages`` stanza for a ``.deb`` file."""
    return (
        "Package: %s\n"
        "Version: %s\n"
        "Architecture: %s\n"
        "Maintainer: %s\n"
        "Depends: %s, %s\n"
        "Filename: %s\n"
        "Size: %d\n"
        "SHA256: %s\n"
        "Description: %s compiler toolchain targeting the JVM\n"
        % (
            package,
            version,
            DEB_ARCH_OF[rpm_arch],
            MAINTAINER,
            TEMURIN_DEPENDS,
            LIBC_DEPENDS,
            filename,
            size,
            sha256,
            package,
        )
    )


def packages_text(entries: list[str]) -> str:
    """Deterministic APT ``Packages`` index from sorted stanzas."""
    return "".join(entry + "\n" for entry in sorted(entries))


def release_text(dist_files: list[tuple[str, int, str]], arches: list[str]) -> str:
    """Deterministic APT ``Release`` index with SHA-256 digests."""
    lines = [
        "Origin: jvm-ghc",
        "Label: jvm-ghc",
        "Suite: stable",
        "Codename: stable",
        "Version: 1.0",
        "Architectures: %s" % " ".join(sorted(arches)),
        "Components: main",
        "Description: jvm-ghc reproducible APT repository",
        "Date: Thu, 01 Jan 1970 00:00:00 UTC",
        "SHA256:",
    ]
    for relpath, size, sha256 in sorted(dist_files):
        lines.append(" %s %12d %s" % (sha256, size, relpath))
    return "".join(line + "\n" for line in lines)


def primary_xml(entries: list[tuple[str, str, str, int, str, str]]) -> str:
    """YUM ``primary.xml``: ``(name, arch, evr, size, sha256, href)`` rows."""
    lines = [
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<metadata xmlns="http://linux.duke.edu/metadata/common" packages="%d">'
        % len(entries),
    ]
    for name, arch, evr, size, sha256, href in sorted(entries):
        ver, _, rel = evr.partition("-")
        epoch = "0"
        lines += [
            '  <package type="rpm">',
            "    <name>%s</name>" % name,
            "    <arch>%s</arch>" % arch,
            '    <version epoch="%s" ver="%s" rel="%s"/>' % (epoch, ver, rel),
            '    <checksum type="sha256" pkgid="YES">%s</checksum>' % sha256,
            "    <size>%d</size>" % size,
            '    <location href="%s"/>' % href,
            "    <format>",
            "      <license>Apache-2.0</license>",
            '      <file>/usr/bin/%s</file>' % name,
            "    </format>",
            "  </package>",
        ]
    lines.append("</metadata>")
    return "".join(line + "\n" for line in lines)


def repomd_xml(primary_relpath: str, size: int, sha256: str) -> str:
    """YUM ``repomd.xml`` manifest for one repository ``primary.xml``."""
    return (
        '<?xml version="1.0" encoding="UTF-8"?>\n'
        '<repomd xmlns="http://linux.duke.edu/metadata/repo">\n'
        '  <data type="primary">\n'
        "    <checksum type=\"sha256\">%s</checksum>\n"
        '    <location href="%s"/>\n'
        "    <size>%d</size>\n"
        '    <timestamp>0</timestamp>\n'
        "  </data>\n"
        "</repomd>\n" % (sha256, primary_relpath, size)
    )


def normalize_payload_path(name: str) -> str:
    """Map an archive member name to its absolute install path."""
    cleaned = name
    while cleaned.startswith("./") or cleaned.startswith("/"):
        cleaned = cleaned[2:] if cleaned.startswith("./") else cleaned[1:]
    return "/" + cleaned


def payload_path_error(name: str) -> str | None:
    """Fail-closed FHS check: only ``/usr/...`` install paths are allowed.

    Rejects absolute escapes, parent-directory traversal, and leaks into
    the filesystem root, ``/tmp``, ``/root``, or home areas.
    """
    if not name or name in (".", "./", "/"):
        return None
    if ".." in name.split("/"):
        return "path traversal outside /usr: %r" % name
    absolute = normalize_payload_path(name)
    if absolute == "/usr" or absolute.startswith("/usr/"):
        rest = absolute[len("/usr/") :]
        if not rest or rest.endswith("/"):
            return None
        first = rest.split("/")[0]
        if first in ("tmp",):
            return "writable tmp path leak: %r" % name
        return None
    if absolute.startswith("/tmp/") or absolute == "/tmp":
        return "writable /tmp path leak: %r" % name
    if absolute.startswith("/root/") or absolute == "/root":
        return "root path leak: %r" % name
    return "non-FHS install path outside /usr: %r" % name


def check_control_depends(depends: str, errors: list[str], where: str) -> None:
    """Require pinned Temurin and libc dependency constraints."""
    if "temurin-25-jdk" not in depends or "(>=" not in depends:
        errors.append("%s: Depends lacks pinned temurin constraint: %r" % (where, depends))
    if ("libc6" not in depends and "glibc" not in depends) or "(>=" not in depends:
        errors.append("%s: Depends lacks pinned libc constraint: %r" % (where, depends))


def check_unit_text(text: str, errors: list[str], where: str) -> None:
    """Require the hardened non-root ``ghcd`` systemd user unit keys."""
    required = {
        UNIT_EXEC_START: "ExecStart=/usr/bin/ghcd --daemon",
        "Restart=on-failure": "Restart=on-failure",
        "NoNewPrivileges=yes": "NoNewPrivileges hardening key",
    }
    for key, label in required.items():
        if key not in text:
            errors.append("%s: systemd unit lacks %s" % (where, label))
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.startswith("User="):
            errors.append("%s: systemd user unit must not set User= (got %r)" % (where, stripped))
        if stripped == "User=root" or stripped.startswith("User=root"):
            errors.append("%s: systemd unit must be non-root" % where)


def parse_control(text: str) -> dict[str, str]:
    """Parse a Debian ``control`` stanza into a field dict."""
    fields: dict[str, str] = {}
    for line in text.splitlines():
        if line.startswith((" ", "\t")) or ":" not in line:
            continue
        key, _, value = line.partition(":")
        fields[key.strip()] = value.strip()
    return fields


def relocatable_archive_name(version: str, arch: str) -> str:
    """File name of the real relocatable archive backing ``arch``.

    Fails closed with ``ValueError`` on malformed version/arch input.
    """
    check_rpm_arch(arch)
    return "ghc-jvm-%s-%s.tar.gz" % (
        check_version(version),
        RELOCATABLE_TARGET_OF[arch],
    )


def _load_relocatable_builder():  # pragma: no cover - thin import shim
    """Import ``scripts/build_relocatable_archive.py`` by path."""
    import importlib.util

    script = Path(__file__).resolve().parent / "build_relocatable_archive.py"
    spec = importlib.util.spec_from_file_location(
        "build_relocatable_archive", script
    )
    if spec is None or spec.loader is None:
        raise ValueError("cannot load build_relocatable_archive.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def require_relocatable_tarballs(
    relocatable_dir: Path, version: str, arches: tuple[str, ...]
) -> dict[str, str]:
    """Pin the real relocatable Linux tarballs; return ``{arch: sha256}``.

    Fails closed with ``ValueError`` when a tarball is missing, carries a
    digest that disagrees with its ``SHA256SUMS`` sidecar, or fails the
    relocatable ``verify_archive`` audit (traversal members, broken
    MANIFEST, lost executable bits). No repository file may be written
    until every backing tarball verifies clean.
    """
    check_version(version)
    builder = _load_relocatable_builder()
    pinned: dict[str, str] = {}
    for arch in arches:
        check_rpm_arch(arch)
        archive = relocatable_dir / relocatable_archive_name(version, arch)
        if not archive.is_file():
            raise ValueError("missing relocatable tarball: %s" % archive)
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        sidecar = archive.parent / "SHA256SUMS"
        if sidecar.is_file():
            entries = {
                parts[-1]: parts[0]
                for line in sidecar.read_text(encoding="utf-8").splitlines()
                if len(parts := line.split()) >= 2
            }
            if archive.name in entries and entries[archive.name] != digest:
                raise ValueError("digest mismatch for %s" % archive)
        failures = builder.verify_archive(
            archive, RELOCATABLE_TARGET_OF[arch]
        )
        if failures:
            raise ValueError(
                "relocatable tarball %s failed audit: %s"
                % (archive, "; ".join(failures))
            )
        pinned[arch] = digest
    return pinned


def relocatable_sources_text(
    version: str, pinned: dict[str, str]
) -> str:
    """Deterministic ``relocatable-sources.txt`` pinning backing tarballs."""
    lines = [
        "# Relocatable source archives backing this repository.",
        "# version %s; each row: <rpm-arch> <ghc-triple> <file> <sha256>." % version,
    ]
    for arch in sorted(pinned):
        lines.append(
            "%s %s %s %s"
            % (
                arch,
                LINUX_TARGET_TRIPLE_OF[arch],
                relocatable_archive_name(version, arch),
                pinned[arch],
            )
        )
    return "".join(line + "\n" for line in lines)


def sha256sums_text(records: list[tuple[str, str]]) -> str:
    """Deterministic ``SHA256SUMS`` signature manifest (``digest  relpath``)."""
    return "".join("%s  %s\n" % (digest, relpath) for digest, relpath in sorted(records))


def build_tree(out: Path, version: str, arches: tuple[str, ...] = RPM_ARCHES,
               relocatable_dir: Path | None = None,
               require_tarballs: bool = False) -> list[Path]:
    """Write the full repository tree under ``out``; return written files.

    When ``require_tarballs`` is set, the real relocatable Linux tarballs
    under ``relocatable_dir`` are verified first and fail the build closed
    before any repository file is written; their digests are pinned in
    ``relocatable-sources.txt``.
    """
    check_version(version)
    for arch in arches:
        check_rpm_arch(arch)
    pinned: dict[str, str] = {}
    if require_tarballs:
        if relocatable_dir is None:
            raise ValueError("--require-tarballs needs --relocatable-dir")
        pinned = require_relocatable_tarballs(relocatable_dir, version, arches)
    written: list[Path] = []

    def emit(relpath: str, data: bytes) -> Path:
        if ".." in relpath.split("/") or not relpath or relpath.startswith("/"):
            raise ValueError("refusing to emit escaping path: %r" % relpath)
        target = out / relpath
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
        written.append(target)
        return target

    deb_records: dict[str, list[tuple[str, str, str, int, str, str]]] = {}
    for arch in arches:
        deb_arch = DEB_ARCH_OF[arch]
        stanzas: list[str] = []
        for package in PACKAGES:
            blob = build_deb_bytes(package, version, arch)
            relpath = "pool/%s" % deb_filename(package, version, arch)
            emit(relpath, blob)
            stanzas.append(
                packages_entry(
                    package,
                    version,
                    arch,
                    relpath,
                    len(blob),
                    hashlib.sha256(blob).hexdigest(),
                )
            )
        deb_records[deb_arch] = stanzas
        emit(
            "apt/dists/stable/main/binary-%s/Packages" % deb_arch,
            packages_text(stanzas).encode(),
        )

    dist_files: list[tuple[str, int, str]] = []
    for deb_arch in sorted(deb_records):
        relpath = "apt/dists/stable/main/binary-%s/Packages" % deb_arch
        blob = (out / relpath).read_bytes()
        dist_files.append((relpath, len(blob), hashlib.sha256(blob).hexdigest()))
    emit("apt/dists/stable/Release", release_text(dist_files, sorted(deb_records)).encode())

    for arch in arches:
        rows: list[tuple[str, str, str, int, str, str]] = []
        for package in PACKAGES:
            emit("rpm/SPECS/%s-%s.spec" % (package, arch), spec_text(package, version, arch).encode())
            blob = build_rpm_bytes(package, version, arch)
            relpath = "rpm/repo/%s/%s" % (arch, rpm_filename(package, version, arch))
            emit(relpath, blob)
            rows.append(
                (
                    package,
                    arch,
                    "%s-%s" % (version, RELEASE),
                    len(blob),
                    hashlib.sha256(blob).hexdigest(),
                    relpath,
                )
            )
        primary = primary_xml(rows).encode()
        emit("rpm/repo/%s/repodata/primary.xml" % arch, primary)
        emit(
            "rpm/repo/%s/repodata/repomd.xml" % arch,
            repomd_xml(
                "repodata/primary.xml", len(primary), hashlib.sha256(primary).hexdigest()
            ).encode(),
        )
    if pinned:
        emit(
            "relocatable-sources.txt",
            relocatable_sources_text(version, pinned).encode(),
        )
    sums_records = [
        (
            hashlib.sha256(target.read_bytes()).hexdigest(),
            target.relative_to(out).as_posix(),
        )
        for target in written
    ]
    emit("SHA256SUMS", sha256sums_text(sums_records).encode())
    return written


def verify_deb(path: Path, package: str, version: str, rpm_arch: str,
               errors: list[str]) -> None:
    """Audit one ``.deb`` file; appends human-readable failures."""
    where = str(path)
    try:
        members = read_ar(path.read_bytes())
    except ValueError as exc:
        errors.append("%s: unreadable deb archive: %s" % (where, exc))
        return
    names = [name for name, _data in members]
    if names != ["debian-binary", "control.tar.gz", "data.tar.gz"]:
        errors.append("%s: unexpected deb members: %s" % (where, names))
        return
    by_name = dict(members)
    if by_name["debian-binary"] != b"2.0\n":
        errors.append("%s: bad debian-binary marker" % where)
    try:
        control_files = {n.lstrip("./"): d for n, _m, d in read_tar_gz(by_name["control.tar.gz"])}
        data_files = [(n, m, d) for n, m, d in read_tar_gz(by_name["data.tar.gz"])]
    except (ValueError, EOFError, OSError) as exc:
        errors.append("%s: unreadable deb tarball: %s" % (where, exc))
        return
    control = parse_control(control_files.get("control", b"").decode("utf-8", "replace"))
    if control.get("Package") != package:
        errors.append("%s: control Package mismatch: %r" % (where, control.get("Package")))
    if control.get("Version") != version:
        errors.append("%s: control Version mismatch: %r" % (where, control.get("Version")))
    if control.get("Architecture") != DEB_ARCH_OF[rpm_arch]:
        errors.append("%s: control Architecture mismatch: %r" % (where, control.get("Architecture")))
    check_control_depends(control.get("Depends", ""), errors, where + " control")
    md5_expected = {
        line.split()[-1]: line.split()[0]
        for line in control_files.get("md5sums", b"").decode().splitlines()
        if line.split()
    }
    seen: set[str] = set()
    for name, _mode, data in data_files:
        problem = payload_path_error(name)
        if problem is not None:
            errors.append("%s data: %s" % (where, problem))
        stripped = name
        while stripped.startswith("./") or stripped.startswith("/"):
            stripped = stripped[2:] if stripped.startswith("./") else stripped[1:]
        seen.add(stripped)
        digest = hashlib.md5(data).hexdigest()
        if md5_expected.get(stripped) != digest:
            errors.append("%s data: md5sums mismatch for %s" % (where, stripped))
    expected = {path for path, _mode, _data in payload_files(package, version)}
    if seen != expected:
        errors.append(
            "%s data: payload mismatch: extra=%s missing=%s"
            % (where, sorted(seen - expected), sorted(expected - seen))
        )
    if package == "ghcd":
        by_path = {n.lstrip("./").lstrip("/"): d for n, _m, d in data_files}
        unit = by_path.get(UNIT_PATH)
        if unit is None:
            errors.append("%s data: missing systemd user unit %s" % (where, UNIT_PATH))
        else:
            check_unit_text(unit.decode("utf-8", "replace"), errors, where + " unit")


def verify_rpm(path: Path, package: str, version: str, arch: str,
               errors: list[str]) -> None:
    """Audit one RPM package file; appends human-readable failures."""
    where = str(path)
    try:
        table, _header, payload_gz = read_rpm(path.read_bytes())
    except ValueError as exc:
        errors.append("%s: unreadable rpm: %s" % (where, exc))
        return
    for tag, want in ((TAG_NAME, package), (TAG_VERSION, version),
                      (TAG_RELEASE, RELEASE), (TAG_ARCH, arch)):
        try:
            got = rpm_string(table, tag)
        except KeyError:
            errors.append("%s: rpm header lacks tag %d" % (where, tag))
            continue
        if got != want:
            errors.append("%s: rpm tag %d mismatch: %r != %r" % (where, tag, got, want))
    try:
        names = rpm_string_array(table, TAG_REQUIRENAME)
        req_versions = rpm_string_array(table, TAG_REQUIREVERSION)
        req_flags = rpm_int32_array(table, TAG_REQUIREFLAGS)
    except KeyError as exc:
        errors.append("%s: rpm header lacks requires: %s" % (where, exc))
        return
    reqs = dict(zip(names, zip(req_flags, req_versions)))
    for req_name, req_ver in (
        (RPM_TEMURIN_REQUIRE[0], RPM_TEMURIN_REQUIRE[2]),
        (RPM_GLIBC_REQUIRE[0], RPM_GLIBC_REQUIRE[2]),
    ):
        if req_name not in reqs:
            errors.append("%s: rpm lacks Requires: %s" % (where, req_name))
        elif reqs[req_name] != (12, req_ver):
            errors.append("%s: rpm Requires %s not pinned >= %s" % (where, req_name, req_ver))
    try:
        basenames = rpm_string_array(table, TAG_BASENAMES)
        dirnames = rpm_string_array(table, TAG_DIRNAMES)
        dirindexes = rpm_int32_array(table, TAG_DIRINDEXES)
        digests = rpm_string_array(table, TAG_FILEDIGESTS)
    except KeyError as exc:
        errors.append("%s: rpm header lacks file list: %s" % (where, exc))
        return
    header_paths = [dirnames[i] + base for i, base in zip(dirindexes, basenames)]
    try:
        payload_files_now = read_cpio_newc(gzip.decompress(payload_gz))
    except (ValueError, EOFError, OSError) as exc:
        errors.append("%s: unreadable rpm payload: %s" % (where, exc))
        return
    payload_by_path = {name: data for name, _mode, data in payload_files_now}
    if sorted(header_paths) != sorted(payload_by_path):
        errors.append("%s: rpm header file list differs from payload" % where)
    for name, _mode, data in payload_files_now:
        problem = payload_path_error(name)
        if problem is not None:
            errors.append("%s payload: %s" % (where, problem))
    by_digest_path = dict(zip(header_paths, digests))
    for name, data in payload_by_path.items():
        if by_digest_path.get(name) != hashlib.sha256(data).hexdigest():
            errors.append("%s payload: FILEDIGESTS mismatch for %s" % (where, name))
    if package == "ghcd":
        unit = payload_by_path.get(UNIT_PATH)
        if unit is None:
            errors.append("%s payload: missing systemd user unit %s" % (where, UNIT_PATH))
        else:
            check_unit_text(unit.decode("utf-8", "replace"), errors, where + " unit")
    expected = {path for path, _mode, _data in payload_files(package, version)}
    if set(payload_by_path) != expected:
        errors.append(
            "%s payload: file set mismatch: extra=%s missing=%s"
            % (
                where,
                sorted(set(payload_by_path) - expected),
                sorted(expected - set(payload_by_path)),
            )
        )


def verify_signature_manifest(out: Path, errors: list[str]) -> None:
    """Audit the top-level ``SHA256SUMS`` signature manifest.

    Every file in the tree (other than the manifest itself) must be listed
    with an exact matching SHA-256 digest. Unlisted files are *unsigned*
    and refused; listed-but-missing or digest-mismatched files are
    refused as tampering. Escaping paths in the manifest are refused.
    """
    sums_path = out / "SHA256SUMS"
    if not sums_path.is_file():
        errors.append("missing signature manifest: SHA256SUMS")
        return
    listed: dict[str, str] = {}
    for line in sums_path.read_text(encoding="utf-8").splitlines():
        if not line.strip():
            continue
        parts = line.split()
        if len(parts) < 2:
            errors.append("malformed SHA256SUMS line: %r" % line)
            continue
        digest, relpath = parts[0], parts[-1]
        if (
            not relpath
            or relpath == "SHA256SUMS"
            or relpath.startswith("/")
            or ".." in relpath.split("/")
        ):
            errors.append("SHA256SUMS refuses escaping path: %r" % relpath)
            continue
        if not re.fullmatch(r"[0-9a-f]{64}", digest):
            errors.append("SHA256SUMS malformed digest for %s" % relpath)
            continue
        listed[relpath] = digest
    on_disk = {
        path.relative_to(out).as_posix()
        for path in out.rglob("*")
        if path.is_file() and path.name != "SHA256SUMS"
    }
    for relpath in sorted(on_disk - set(listed)):
        errors.append("unsigned file not covered by SHA256SUMS: %s" % relpath)
    for relpath in sorted(set(listed)):
        target = out / relpath
        if not target.is_file():
            errors.append("SHA256SUMS lists missing file: %s" % relpath)
        elif hashlib.sha256(target.read_bytes()).hexdigest() != listed[relpath]:
            errors.append("SHA256SUMS digest mismatch: %s" % relpath)


def verify_relocatable_sources(out: Path, relocatable_dir: Path | None,
                               errors: list[str]) -> None:
    """Audit ``relocatable-sources.txt`` against the backing tarballs.

    When ``relocatable_dir`` is given, every pinned tarball digest is
    re-checked against the on-disk archive; a missing or mismatched
    backing tarball fails closed. Without the directory only the manifest
    shape (known arches, well-formed digests, exact file names) is
    audited.
    """
    sources_path = out / "relocatable-sources.txt"
    if not sources_path.is_file():
        return
    for line in sources_path.read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        parts = line.split()
        if len(parts) != 4:
            errors.append("malformed relocatable-sources row: %r" % line)
            continue
        arch, triple, filename, digest = parts
        if arch not in RPM_ARCHES:
            errors.append("relocatable-sources unknown arch: %r" % arch)
            continue
        if triple != LINUX_TARGET_TRIPLE_OF[arch]:
            errors.append("relocatable-sources triple mismatch: %r" % line)
            continue
        if (
            not filename.startswith("ghc-jvm-")
            or not filename.endswith("-%s.tar.gz" % RELOCATABLE_TARGET_OF[arch])
        ):
            errors.append("relocatable-sources filename mismatch: %r" % line)
            continue
        if not re.fullmatch(r"[0-9a-f]{64}", digest):
            errors.append("relocatable-sources malformed digest: %r" % line)
            continue
        if relocatable_dir is not None:
            archive = relocatable_dir / filename
            if not archive.is_file():
                errors.append("backing tarball missing: %s" % filename)
            elif hashlib.sha256(archive.read_bytes()).hexdigest() != digest:
                errors.append("backing tarball digest mismatch: %s" % filename)


def verify_tree(out: Path, version: str,
                arches: tuple[str, ...] = RPM_ARCHES,
                relocatable_dir: Path | None = None) -> list[str]:
    """Audit a repository tree; returns the list of failures (empty is OK)."""
    errors: list[str] = []
    try:
        check_version(version)
        for arch in arches:
            check_rpm_arch(arch)
    except ValueError as exc:
        return ["%s: %s" % (out, exc)]
    for arch in arches:
        deb_arch = DEB_ARCH_OF[arch]
        stanzas: list[str] = []
        for package in PACKAGES:
            relpath = "pool/%s" % deb_filename(package, version, arch)
            deb_path = out / relpath
            if not deb_path.is_file():
                errors.append("missing deb: %s" % relpath)
                continue
            blob = deb_path.read_bytes()
            verify_deb(deb_path, package, version, arch, errors)
            stanzas.append(
                packages_entry(
                    package, version, arch, relpath, len(blob),
                    hashlib.sha256(blob).hexdigest(),
                )
            )
        packages_relpath = "apt/dists/stable/main/binary-%s/Packages" % deb_arch
        packages_path = out / packages_relpath
        if not packages_path.is_file():
            errors.append("missing APT index: %s" % packages_relpath)
        elif packages_path.read_bytes() != packages_text(stanzas).encode():
            errors.append("APT Packages index mismatch: %s" % packages_relpath)
    release_path = out / "apt/dists/stable/Release"
    if not release_path.is_file():
        errors.append("missing APT Release index")
    else:
        dist_files = []
        for arch in arches:
            relpath = "apt/dists/stable/main/binary-%s/Packages" % DEB_ARCH_OF[arch]
            target = out / relpath
            if target.is_file():
                blob = target.read_bytes()
                dist_files.append((relpath, len(blob), hashlib.sha256(blob).hexdigest()))
        if release_path.read_bytes() != release_text(
            dist_files, sorted({DEB_ARCH_OF[a] for a in arches})
        ).encode():
            errors.append("APT Release digest mismatch")
    for arch in arches:
        for package in PACKAGES:
            spec_relpath = "rpm/SPECS/%s-%s.spec" % (package, arch)
            spec_target = out / spec_relpath
            if not spec_target.is_file():
                errors.append("missing spec: %s" % spec_relpath)
            elif spec_target.read_text() != spec_text(package, version, arch):
                errors.append("spec mismatch: %s" % spec_relpath)
            relpath = "rpm/repo/%s/%s" % (arch, rpm_filename(package, version, arch))
            rpm_path = out / relpath
            if not rpm_path.is_file():
                errors.append("missing rpm: %s" % relpath)
                continue
            verify_rpm(rpm_path, package, version, arch, errors)
        repodata = out / ("rpm/repo/%s/repodata" % arch)
        rows = []
        for package in PACKAGES:
            relpath = "rpm/repo/%s/%s" % (arch, rpm_filename(package, version, arch))
            target = out / relpath
            if not target.is_file():
                continue
            blob = target.read_bytes()
            rows.append(
                (
                    package,
                    arch,
                    "%s-%s" % (version, RELEASE),
                    len(blob),
                    hashlib.sha256(blob).hexdigest(),
                    relpath,
                )
            )
        primary_blob = primary_xml(rows).encode()
        primary_path = repodata / "primary.xml"
        if not primary_path.is_file():
            errors.append("missing primary.xml for arch %s" % arch)
        elif primary_path.read_bytes() != primary_blob:
            errors.append("primary.xml mismatch for arch %s" % arch)
        else:
            repomd_blob = repomd_xml(
                "repodata/primary.xml", len(primary_blob),
                hashlib.sha256(primary_blob).hexdigest(),
            ).encode()
            if not (repodata / "repomd.xml").is_file():
                errors.append("missing repomd.xml for arch %s" % arch)
            elif (repodata / "repomd.xml").read_bytes() != repomd_blob:
                errors.append("repomd.xml digest mismatch for arch %s" % arch)
    verify_signature_manifest(out, errors)
    verify_relocatable_sources(out, relocatable_dir, errors)
    return errors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", required=True, help="repository root to write")
    parser.add_argument("--version", required=True, help="release version (e.g. 0.1.0)")
    parser.add_argument(
        "--arch",
        action="append",
        default=[],
        choices=list(RPM_ARCHES),
        help="RPM arch to emit (repeatable; default: all)",
    )
    parser.add_argument(
        "--verify",
        action="store_true",
        help="audit the written tree and fail closed on any violation",
    )
    parser.add_argument(
        "--relocatable-dir",
        default=None,
        help="directory holding the real relocatable Linux tarballs",
    )
    parser.add_argument(
        "--require-tarballs",
        action="store_true",
        help="verify the backing relocatable tarballs and pin them",
    )
    args = parser.parse_args(argv)
    out = Path(args.out)
    arches = tuple(args.arch) if args.arch else RPM_ARCHES
    relocatable_dir = Path(args.relocatable_dir) if args.relocatable_dir else None
    try:
        build_tree(out, args.version, arches, relocatable_dir, args.require_tarballs)
    except ValueError as exc:
        print("build_linux_pkg_repos: error: %s" % exc, file=sys.stderr)
        return 2
    if args.verify:
        failures = verify_tree(out, args.version, arches, relocatable_dir)
        for failure in failures:
            print("verify: %s" % failure, file=sys.stderr)
        if failures:
            return 1
        print("verify: OK (%s, arches: %s)" % (args.version, ",".join(arches)))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())




