# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``.pkg-cas`` binary reader bounds/cycle/corrupt-input hardening.

Covers the fail-closed binary front door shared by ``PkgCasFormat``
(codec, ``checkRange``, ``alignUp64Checked``), ``PkgCasUnitLoader``
(``openUnitPack``: header/magic/version/TOC/digest/WAY/dependency
resolution), and ``PkgCasWriter`` (``buildCodeSec`` reloc-addend range
gate). The governing quality bars are INV-QUAL-003 (bit-flip /
truncation / cycle fuzzing with ``0`` crashes or hangs), INV-QUAL-004
(total decoders, no partial operators), and INV-QUAL-007 (a ``+`` /
``-`` / regression triad for every defect fixed).

The hardening under test:

* ``getI32le`` sign-extends the wire word. The old decoder was
  ``fromIntegral w32 -> Int``, which zero-extends on 64-bit targets and
  decodes ``0xFFFFFFFF`` as ``4294967295`` instead of ``-1``. The
  regression leg pins the exact wire vectors (``0xFFFFFFFF -> -1``,
  ``0x80000000 -> -2147483648``) that the old code failed.
* ``putI32le`` documents its low-32-bits contract and the writer refuses
  out-of-range ``relAddend`` values before emitting (``buildCodeSec``
  fails closed instead of wrapping the wire word).
* ``alignUp64Checked`` refuses untrusted sizes that would round past the
  64-bit range instead of wrapping.
* ``parseMemToc`` bounds ``sc`` by ``maxSectionCount`` before
  materializing the index list (defense in depth behind the 4..11
  header gate).
* ``parseMemStr`` refuses wrapping ``descBase`` / ``modBase`` /
  ``availBase`` geometry with attribution instead of misparsing.

Test strategy (CPU-light by design: stdlib only, no toolchain
subprocesses, whole file runs in well under 10 seconds):

* A faithful structural mirror of the hardened checks (``checkRange`` /
  LE codec / header / TOC / digest / WAY / dependency closure / Kahn
  order) is implemented below in pure Python over a minimal 4-section
  corpus layout (UNIT/WAY/DEPS/PADS) that exercises the exact same
  check shapes as the v1 reader: magic, version, ``totalByteSize``,
  64-multiple sizing, TOC bounds/overlap/required-section gates,
  per-section SHA-256 re-verification, WAY ``{1,2,3}`` projection, and
  dependency-cycle refusal. The mirror is a structural oracle for the
  check shapes, not a byte-identical v1 reimplementation.
* The regression leg pins the defect vectors and asserts the Haskell
  sources carry the corresponding fail-closed guards.
* The positive leg builds a valid multi-unit DAG corpus, roundtrips it
  through the mirror (parse, digest agreement, deterministic
  dependencies-first order under input permutation, WAY projection),
  and asserts the Haskell multi-unit guards exist.
* The negative leg runs seeded bit-flip / truncation / cycle /
  malformed-geometry fuzzing against the mirror: every variant is
  refused with an attributed ``(section, off, len, reason)`` tuple, no
  variant raises an unmodelled exception, and the loop is wall-clock
  bounded. Each fuzz class is paired with a source-guard assertion
  naming the Haskell check that refuses the same class live.
"""

from __future__ import annotations

import hashlib
import struct
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HS_FORMAT = ROOT / "native-hs" / "mstg" / "PkgCasFormat.hs"
HS_LOADER = ROOT / "native-hs" / "mstg" / "PkgCasUnitLoader.hs"
HS_WRITER = ROOT / "native-hs" / "mstg" / "PkgCasWriter.hs"

MAGIC = b"GHCPKGC1"
VERSION = 1
HEADER_SIZE = 128
AUTH_SIZE = 64
TOC_BASE = 0xC0
TOC_ENTRY = 64
MAX_SECTIONS = 32
WAY_ABI = 1
WAY_CODES = (1, 2, 3)
MASK64 = (1 << 64) - 1

TAG_UNIT = 0x54494E55  # "UNIT"
TAG_WAY = 0x20594157  # "WAY "
TAG_DEPS = 0x53504544  # "DEPS"
TAG_PADS = 0x53444150  # "PADS"


class CorruptError(Exception):
    """Attributed refusal mirroring ``PkgCasError``."""

    def __init__(self, section: str, off: int, ln: int, reason: str) -> None:
        super().__init__("%s @%d+%d: %s" % (section, off, ln, reason))
        self.section = section
        self.off = off
        self.length = ln
        self.reason = reason


def corrupt(section: str, off: int, ln: int, reason: str) -> CorruptError:
    return CorruptError(section, off, ln, reason)


def check_range(section: str, total: int, off: int, ln: int) -> None:
    if off > total:
        raise corrupt(section, off, ln, "offset past end of file")
    if ln > total:
        raise corrupt(section, off, ln, "length exceeds file size")
    if (off + ln) & MASK64 < off:
        raise corrupt(section, off, ln, "offset+length wraps")
    if off + ln > total:
        raise corrupt(section, off, ln, "slice past end of file")


def get_u16le(buf: bytes, off: int) -> int:
    check_range("codec", len(buf), off, 2)
    return struct.unpack_from("<H", buf, off)[0]


def get_u32le(buf: bytes, off: int) -> int:
    check_range("codec", len(buf), off, 4)
    return struct.unpack_from("<I", buf, off)[0]


def get_u64le(buf: bytes, off: int) -> int:
    check_range("codec", len(buf), off, 8)
    return struct.unpack_from("<Q", buf, off)[0]


def get_i32le(buf: bytes, off: int) -> int:
    """Sign-extending decoder: the fixed ``getI32le`` semantics."""
    w = get_u32le(buf, off)
    return w if w < 0x80000000 else w - 0x100000000


def get_i32le_old_buggy(buf: bytes, off: int) -> int:
    """The pre-fix semantics: ``fromIntegral`` zero-extends on 64-bit."""
    return get_u32le(buf, off)


def align_up64(n: int) -> int:
    return ((n + 63) // 64) * 64


def align_up64_checked(section: str, n: int) -> int:
    if n > MASK64 - 63:
        raise corrupt(section, n, 63, "size rounds past 64-bit range")
    return align_up64(n & MASK64)


# ------------------------------------------------------------ corpus model


def pad64(body: bytes) -> bytes:
    return body + b"\x00" * ((-len(body)) % 64)


def build_unit(uid: str, dep_hashes: list[bytes],
               abi: tuple[bytes, bytes, bytes, int, int, int] | None = None,
               way_rows: list[tuple[int, int, int, int]] | None = None) -> bytes:
    """Render one minimal 4-section corpus pack for ``uid``.

    Sections are UNIT (interface hash + ``uidLen`` + uid, zero-padded),
    WAY (``nWays``/``abiVer``/``flags``/``reserved`` + rows), DEPS
    (``count`` + ``count`` x 32-byte target hashes), and PADS (zero
    filler so the header ``4..11`` section-count gate is exercised with
    ``sc == 4``). Every body is SHA-256 covered by its TOC digest and
    the header+TOC digest is covered by the auth prefix, exactly like
    the v1 integrity rule the fuzz must defeat.
    """
    wire, call, rts, backend, bits, purity = (
        abi if abi is not None
        else (hashlib.sha256(b"wire").digest(), hashlib.sha256(b"call").digest(),
              hashlib.sha256(b"rts").digest(), 1, 8, 1))
    uid_b = uid.encode("utf-8")
    iface = hashlib.sha256(b"iface:" + uid_b).digest()
    unit_body = pad64(iface + struct.pack("<I", len(uid_b)) + uid_b)
    rows = way_rows if way_rows is not None else [(1, 1, 1, 0), (2, 2, 2, 0), (3, 3, 3, 0)]
    way_body = pad64(struct.pack("<IIII", len(rows), WAY_ABI, 0, 0) +
                     b"".join(struct.pack("<IIII", *r) for r in rows))
    deps_body = pad64(struct.pack("<I", len(dep_hashes)) + b"".join(dep_hashes))
    pads_body = b"\x00" * 64
    sections = [(TAG_UNIT, 1, unit_body), (TAG_WAY, len(rows), way_body),
                (TAG_DEPS, len(dep_hashes), deps_body), (TAG_PADS, 0, pads_body)]
    toc_len = len(sections) * TOC_ENTRY
    bases: list[tuple[int, int, bytes]] = []
    base = align_up64(TOC_BASE + toc_len)
    for _tag, _elems, body in sections:
        bases.append((base, len(body), body))
        base = align_up64(base + len(body))
    total = base
    toc_raw = b""
    for (tag, elems, body), (off, ln, _b) in zip(sections, bases):
        toc_raw += (struct.pack("<IIQQQ", tag, 0, off, ln, elems)
                    + hashlib.sha256(body).digest())
    header = bytearray(HEADER_SIZE)
    header[0:8] = MAGIC
    struct.pack_into("<H", header, 0x08, VERSION)
    struct.pack_into("<H", header, 0x0A, 0)
    header[0x0C:0x2C] = wire
    header[0x2C:0x4C] = call
    header[0x4C:0x6C] = rts
    header[0x6C] = backend
    header[0x6D] = bits
    header[0x6E] = purity
    struct.pack_into("<Q", header, 0x70, total)
    struct.pack_into("<I", header, 0x78, len(sections))
    struct.pack_into("<I", header, 0x7C, toc_len)
    auth = hashlib.sha256(bytes(header) + toc_raw).digest() + hashlib.sha256(uid_b).digest()
    out = bytearray(total)
    out[0:HEADER_SIZE] = bytes(header)
    out[HEADER_SIZE:HEADER_SIZE + AUTH_SIZE] = auth
    out[TOC_BASE:TOC_BASE + toc_len] = toc_raw
    for (off, _ln, body) in bases:
        out[off:off + len(body)] = body
    return bytes(out)


class UnitPack:
    def __init__(self, raw: bytes, uid: str, self_hash: bytes,
                 abi: tuple, ways: list[tuple[int, int, int, int]],
                 deps: list[bytes]) -> None:
        self.raw = raw
        self.uid = uid
        self.self_hash = self_hash
        self.abi = abi
        self.ways = ways
        self.deps = deps


def open_pack(raw: bytes) -> UnitPack:
    """Structural mirror of ``PkgCasUnitLoader.openUnitPack``."""
    total = len(raw)
    if total < HEADER_SIZE + AUTH_SIZE:
        raise corrupt("mem-header", 0, total, "pack smaller than header+auth")
    if total % 64 != 0:
        raise corrupt("mem-header", 0, total, "pack size not 64-multiple")
    if raw[0:8] != MAGIC:
        raise corrupt("mem-header", 0, 8, "bad magic")
    if get_u16le(raw, 0x08) != VERSION:
        raise corrupt("mem-header", 0x08, 2, "unsupported version")
    wire, call, rts = raw[0x0C:0x2C], raw[0x2C:0x4C], raw[0x4C:0x6C]
    abi = (wire, call, rts, raw[0x6C], raw[0x6D], raw[0x6E])
    if get_u64le(raw, 0x70) != total:
        raise corrupt("mem-header", 0x70, 8, "totalByteSize mismatch")
    sc, tl = get_u32le(raw, 0x78), get_u32le(raw, 0x7C)
    if sc > MAX_SECTIONS:
        raise corrupt("mem-header", 0x78, 4, "sectionCount exceeds bound")
    if sc < 4 or sc > 11:
        raise corrupt("mem-header", 0x78, 4, "sectionCount outside v1 4..11")
    if tl != sc * TOC_ENTRY:
        raise corrupt("mem-header", 0x7C, 4, "tocByteLen != sectionCount*64")
    toc_end = TOC_BASE + tl
    if toc_end > total:
        raise corrupt("mem-header", 0xC0, tl, "TOC past end of pack")
    toc_raw = raw[TOC_BASE:TOC_BASE + tl]
    auth = raw[HEADER_SIZE:HEADER_SIZE + AUTH_SIZE]
    if hashlib.sha256(raw[0:HEADER_SIZE] + toc_raw).digest() != auth[0:32]:
        raise corrupt("mem-header", 0, 192, "header+TOC digest mismatch")
    entries = []
    for i in range(sc):
        b = i * TOC_ENTRY
        entries.append((get_u32le(toc_raw, b), get_u64le(toc_raw, b + 8),
                        get_u64le(toc_raw, b + 16), get_u64le(toc_raw, b + 24),
                        toc_raw[b + 32:b + 64]))
    for tag, off, ln, elems, _sha in entries:
        check_range("mem-toc", total, off, ln)
        if off % 64 != 0:
            raise corrupt("mem-toc", off, ln, "misaligned offset")
        if ln % 64 != 0:
            raise corrupt("mem-toc", off, ln, "section length not 64-multiple")
        if off < toc_end:
            raise corrupt("mem-toc", off, ln, "section overlaps header/TOC")
    for (_, o1, l1, _, _), (_, o2, l2, _, _) in zip(sorted(entries, key=lambda e: e[1])[:-1],
                                                    sorted(entries, key=lambda e: e[1])[1:]):
        if o2 < o1 + l1:
            raise corrupt("mem-toc", o2, l2, "overlapping sections")
    by_tag: dict[int, tuple[int, int, int, bytes]] = {}
    for tag, off, ln, elems, sha in entries:
        if tag in by_tag:
            raise corrupt("mem-toc", 0, 0, "duplicate section")
        by_tag[tag] = (off, ln, elems, sha)
    for need, name in ((TAG_UNIT, "UNIT"), (TAG_WAY, "WAY"), (TAG_DEPS, "DEPS")):
        if need not in by_tag:
            raise corrupt("mem-toc", 0, 0, "missing section: " + name)
    for _tag, (off, ln, _elems, sha) in by_tag.items():
        if hashlib.sha256(raw[off:off + ln]).digest() != sha:
            raise corrupt("mem-verify", off, ln, "section digest mismatch")
    uoff, ulen, uelems, _u = by_tag[TAG_UNIT]
    if uelems != 1:
        raise corrupt("mem-UNIT", uoff, ulen, "elemCount != 1")
    ubody = raw[uoff:uoff + ulen]
    uid_len = get_u32le(ubody, 32)
    check_range("mem-UNIT", ulen, 36, uid_len)
    uid_b = ubody[36:36 + uid_len]
    pad = ubody[36 + uid_len:]
    if any(pad):
        raise corrupt("mem-UNIT", 36 + uid_len, len(pad), "non-zero padding")
    try:
        uid = uid_b.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise corrupt("mem-UNIT", 36, uid_len, "uid is not UTF-8") from exc
    if hashlib.sha256(uid_b).digest() != auth[32:64]:
        raise corrupt("mem-UNIT", 0, 32, "unitIdHash mismatch")
    woff, wlen, welems, _w = by_tag[TAG_WAY]
    wbody = raw[woff:woff + wlen]
    n_ways, abi_ver, flags, reserved = (get_u32le(wbody, 0), get_u32le(wbody, 4),
                                        get_u32le(wbody, 8), get_u32le(wbody, 12))
    if n_ways != 3:
        raise corrupt("mem-WAY", woff, 4, "nWays != 3")
    if abi_ver != WAY_ABI:
        raise corrupt("mem-WAY", woff + 4, 4, "way ABI version mismatch")
    if flags != 0:
        raise corrupt("mem-WAY", woff + 8, 4, "non-zero WAY flags")
    if reserved != 0:
        raise corrupt("mem-WAY", woff + 12, 4, "non-zero WAY reserved")
    if welems != n_ways:
        raise corrupt("mem-WAY", woff, wlen, "elemCount mismatch")
    rows = []
    for i in range(n_ways):
        o = 16 + i * 16
        rows.append((get_u32le(wbody, o), get_u32le(wbody, o + 4),
                     get_u32le(wbody, o + 8), get_u32le(wbody, o + 12)))
    for code, obj, rts_kind, fl in rows:
        if code not in WAY_CODES:
            raise corrupt("mem-WAY", woff, wlen, "way code outside 1..3")
        if obj not in WAY_CODES or rts_kind not in WAY_CODES:
            raise corrupt("mem-WAY", woff, wlen, "obj/rts kind outside 1..3")
        if fl != 0:
            raise corrupt("mem-WAY", woff, wlen, "non-zero way flags")
    if sorted(c for c, _, _, _ in rows) != [1, 2, 3]:
        raise corrupt("mem-WAY", woff, wlen, "way codes are not exactly {1,2,3}")
    doff, dlen, _delems, _d = by_tag[TAG_DEPS]
    dbody = raw[doff:doff + dlen]
    count = get_u32le(dbody, 0)
    if 4 + count * 32 > dlen:
        raise corrupt("mem-DEPS", doff, dlen, "table overruns section")
    deps = [dbody[4 + 32 * i:4 + 32 * (i + 1)] for i in range(count)]
    self_hash = hashlib.sha256(uid_b).digest()
    return UnitPack(raw, uid, self_hash, abi, rows, [h for h in deps if h != self_hash])


def resolve_packs(packs: list[UnitPack]) -> list[UnitPack]:
    """Structural mirror of ``PkgCasUnitLoader.resolveUnitPacks``."""
    uids = [p.uid for p in packs]
    if len(set(uids)) != len(uids):
        dup = sorted(uids)[0] if uids else "?"
        for a, b in zip(sorted(uids), sorted(uids)[1:]):
            if a == b:
                dup = a
        raise corrupt("mem-resolve", 0, 0, "duplicate unit: " + dup)
    if not packs:
        return []
    abi0 = packs[0].abi
    for p in packs:
        if p.abi != abi0:
            raise corrupt("mem-resolve", 0, 0, "ABI skew: " + p.uid)
    by_hash = {p.self_hash: p for p in packs}
    edges: dict[str, list[str]] = {}
    for p in packs:
        providers = []
        for h in p.deps:
            if h not in by_hash:
                raise corrupt("mem-resolve", 0, 0,
                              "unknown unit dependency " + h.hex() + " required by " + p.uid)
            providers.append(by_hash[h].uid)
        edges[p.uid] = sorted(set(providers))
    dependents: dict[str, list[str]] = {}
    for u, ds in edges.items():
        for d in ds:
            dependents.setdefault(d, []).append(u)
    indeg = {u: len(ds) for u, ds in edges.items()}
    ready = sorted(u for u, n in indeg.items() if n == 0)
    order: list[str] = []
    while ready:
        u = ready.pop(0)
        order.append(u)
        for v in dependents.get(u, []):
            indeg[v] -= 1
            if indeg[v] == 0:
                ready.append(v)
        ready.sort()
    if len(order) != len(edges):
        raise corrupt("mem-resolve", 0, 0, "cyclic unit dependency")
    by_uid = {p.uid: p for p in packs}
    return [by_uid[u] for u in order]


def lcg(seed: int) -> int:
    return (seed * 6364136223846793005 + 1442695040888963407) & MASK64


def _src(path: Path) -> str:
    return path.read_text(encoding="utf-8")


# ------------------------------------------------------------ regression leg


class CodecRegression(unittest.TestCase):
    """The exact failing-first vectors for the ``getI32le`` sign bug."""

    def test_i32_wire_vectors_sign_extend(self) -> None:
        vectors = {b"\x00\x00\x00\x00": 0, b"\x01\x00\x00\x00": 1,
                   b"\xff\xff\xff\x7f": 2 ** 31 - 1, b"\x00\x00\x00\x80": -(2 ** 31),
                   b"\xff\xff\xff\xff": -1, b"\xd6\xff\xff\xff": -42}
        for wire, want in vectors.items():
            self.assertEqual(get_i32le(wire, 0), want,
                             "wire %s must decode to %d" % (wire.hex(), want))

    def test_old_decoder_fails_the_reproducer(self) -> None:
        """The pre-fix ``fromIntegral`` decoder fails the ``-1`` vector."""
        self.assertEqual(get_i32le_old_buggy(b"\xff\xff\xff\xff", 0), 4294967295)
        self.assertNotEqual(get_i32le_old_buggy(b"\xff\xff\xff\xff", 0), -1)

    def test_haskell_carries_the_sign_extension_fix(self) -> None:
        src = _src(HS_FORMAT)
        self.assertIn("getI32le", src)
        self.assertIn("fromIntegral w - 0x100000000", src)
        self.assertIn("Note [PkgCas I32 Codec Range and Align Overflow]", src)

    def test_align_checked_vectors_and_haskell_guard(self) -> None:
        self.assertEqual(align_up64_checked("t", 0), 0)
        self.assertEqual(align_up64_checked("t", 1), 64)
        self.assertEqual(align_up64_checked("t", 64), 64)
        self.assertEqual(align_up64_checked("t", 65), 128)
        self.assertEqual(align_up64_checked("t", MASK64 - 63), MASK64 - 63)
        with self.assertRaises(CorruptError):
            align_up64_checked("t", MASK64 - 62)
        with self.assertRaises(CorruptError):
            align_up64_checked("t", MASK64)
        self.assertIn("size rounds past 64-bit range", _src(HS_FORMAT))
        self.assertIn("alignUp64Checked", _src(HS_FORMAT))

    def test_header_geometry_pins(self) -> None:
        self.assertEqual(MAGIC, b"GHCPKGC1")
        self.assertEqual(VERSION, 1)
        fmt = _src(HS_FORMAT)
        for token in ('B.pack [0x47, 0x48, 0x43, 0x50, 0x4B, 0x47, 0x43, 0x31]',
                      "pkgCasVersion = 1", "maxSectionCount = 32",
                      "headerSize = 128", "tocBase = 0xC0", "tocEntrySize = 64"):
            self.assertIn(token, fmt, "format pin missing: " + token)

    def test_cycle_pair_is_double_edged_reproducer(self) -> None:
        """Two units depending on each other must refuse in either order."""
        a_raw = build_unit("a-cyc", [hashlib.sha256(b"b-cyc").digest()])
        b_raw = build_unit("b-cyc", [hashlib.sha256(b"a-cyc").digest()])
        for raws in ((a_raw, b_raw), (b_raw, a_raw)):
            packs = [open_pack(r) for r in raws]
            with self.assertRaises(CorruptError) as ctx:
                resolve_packs(packs)
            self.assertIn("cyclic unit dependency", str(ctx.exception))
        self.assertIn("cyclic unit dependency", _src(HS_LOADER))


# ------------------------------------------------------------ positive leg


def _dag_corpus() -> dict[str, bytes]:
    """A diamond DAG: app -> {lib, util}, lib -> base, util -> base."""
    order = ["base", "lib", "util", "app"]
    raws: dict[str, bytes] = {}
    raws["base"] = build_unit("base", [])
    raws["lib"] = build_unit("lib", [hashlib.sha256(b"base").digest()])
    raws["util"] = build_unit("util", [hashlib.sha256(b"base").digest()])
    raws["app"] = build_unit("app", [hashlib.sha256(b"lib").digest(),
                                     hashlib.sha256(b"util").digest()])
    assert set(order) == set(raws)
    return raws


class ValidCorpusRoundtrip(unittest.TestCase):
    """Valid packs open, verify, and resolve deterministically."""

    def test_dag_resolves_dependencies_first(self) -> None:
        packs = [open_pack(r) for r in _dag_corpus().values()]
        order = [p.uid for p in resolve_packs(packs)]
        self.assertEqual(order[0], "base")
        self.assertEqual(order[-1], "app")
        self.assertEqual(sorted(order), ["app", "base", "lib", "util"])

    def test_resolution_is_input_order_independent(self) -> None:
        raws = _dag_corpus()
        first = [p.uid for p in resolve_packs([open_pack(raws[k]) for k in raws])]
        rev = [p.uid for p in resolve_packs([open_pack(raws[k]) for k in reversed(list(raws))])]
        self.assertEqual(first, rev)

    def test_build_is_byte_deterministic(self) -> None:
        self.assertEqual(build_unit("det", []), build_unit("det", []))
        self.assertEqual(build_unit("det", [hashlib.sha256(b"x").digest()]),
                         build_unit("det", [hashlib.sha256(b"x").digest()]))

    def test_way_projection_covers_all_three_ways(self) -> None:
        pack = open_pack(build_unit("ways", []))
        self.assertEqual(sorted(c for c, _, _, _ in pack.ways), [1, 2, 3])
        for _code, obj, rts_kind, fl in pack.ways:
            self.assertIn(obj, WAY_CODES)
            self.assertIn(rts_kind, WAY_CODES)
            self.assertEqual(fl, 0)

    def test_self_edge_is_dropped_not_cyclic(self) -> None:
        raw = build_unit("self", [hashlib.sha256(b"self").digest()])
        pack = open_pack(raw)
        self.assertEqual(pack.deps, [])
        self.assertEqual([p.uid for p in resolve_packs([pack])], ["self"])

    def test_singleton_and_empty_closures(self) -> None:
        pack = open_pack(build_unit("solo", []))
        self.assertEqual([p.uid for p in resolve_packs([pack])], ["solo"])
        self.assertEqual(resolve_packs([]), [])

    def test_haskell_multi_unit_guards_exist(self) -> None:
        src = _src(HS_LOADER)
        for token in ("duplicate unit", "ABI skew", "unknown unit dependency",
                      "cyclic unit dependency", "nWays != 3",
                      "way codes are not exactly {1,2,3}",
                      "sectionCount outside v1 4..11",
                      "sectionCount exceeds bound",
                      "descriptor base wraps", "module base wraps",
                      "re-export base wraps"):
            self.assertIn(token, src, "loader guard missing: " + token)
        self.assertIn("reloc addend exceeds 32 bits", _src(HS_WRITER))


# ------------------------------------------------------------ negative leg


def flip_byte(raw: bytes, pos: int, xor: int = 0xFF) -> bytes:
    out = bytearray(raw)
    out[pos] ^= xor
    return bytes(out)


def patch(raw: bytes, pos: int, new: bytes) -> bytes:
    return raw[:pos] + new + raw[pos + len(new):]


def repack_with_header(raw: bytes, off: int, fmt: str, value: int) -> bytes:
    """Rewrite a header field WITHOUT fixing digests (must be refused)."""
    return patch(raw, off, struct.pack(fmt, value))


class CorruptFuzz(unittest.TestCase):
    """Seeded bit-flip / truncation / cycle / geometry fuzz: 0 accepts."""

    def test_seeded_bit_flips_all_refused(self) -> None:
        start = time.monotonic()
        raws = _dag_corpus()
        checked = refused = 0
        for name, raw in raws.items():
            seed = 0xCA51 ^ len(raw)
            for idx in range(90):
                seed = lcg(seed + idx * 0x9E3779B97F4A7C15)
                pos = seed % len(raw)
                if idx % 4 == 0:
                    bit = (lcg(seed) % 8)
                    bad = flip_byte(raw, pos, 1 << bit)
                elif idx % 4 == 1:
                    bad = flip_byte(raw, pos)
                elif idx % 4 == 2:
                    bad = patch(raw, pos, struct.pack("<Q", lcg(seed))[:min(8, len(raw) - pos)])
                else:
                    bad = flip_byte(raw, (seed // 7) % len(raw), 0x01)
                self.assertNotEqual(bad, raw, "fuzz variant must differ: %s/%d" % (name, idx))
                checked += 1
                try:
                    pack = open_pack(bad)
                except CorruptError:
                    refused += 1
                else:
                    # A flip that lands in zero padding can survive the
                    # structural parse only if every covered digest still
                    # agrees; anything digest-covered must refuse.
                    resolve_packs([pack])
                    self.fail("corrupt variant accepted: %s/%d" % (name, idx))
        self.assertEqual((checked, refused), (360, 360))
        self.assertLess(time.monotonic() - start, 10.0, "fuzz must finish in <10s")

    def test_truncations_all_refused(self) -> None:
        raw = build_unit("trunc", [hashlib.sha256(b"dep").digest()])
        n = len(raw)
        lengths = {0, 1, 63, 64, 127, 128, 191, 192, n - 1}
        lengths.update(range(0, n, 37))
        lengths.discard(n)
        for ln in sorted(lengths):
            with self.assertRaises(CorruptError, msg="truncation to %d accepted" % ln):
                open_pack(raw[:ln])

    def test_malformed_header_geometry_refused(self) -> None:
        raw = build_unit("geom", [])
        cases = [
            ("bad-magic", flip_byte(raw, 0)),
            ("version-skew", repack_with_header(raw, 0x08, "<H", 2)),
            ("total-skew", repack_with_header(raw, 0x70, "<Q", len(raw) - 64)),
            ("sc-below-range", repack_with_header(raw, 0x78, "<I", 3)),
            ("sc-above-range", repack_with_header(raw, 0x78, "<I", 12)),
            ("sc-above-max", repack_with_header(raw, 0x78, "<I", 33)),
            ("toclen-skew", repack_with_header(raw, 0x7C, "<I", 64)),
            ("empty", b""),
            ("one-byte", b"\xff"),
            ("short-header", raw[:100]),
        ]
        for name, bad in cases:
            with self.assertRaises(CorruptError, msg=name + " accepted"):
                open_pack(bad)

    def test_tampered_sections_refused(self) -> None:
        raw = build_unit("tamper", [hashlib.sha256(b"d").digest()])
        pack = open_pack(raw)
        self.assertEqual(pack.uid, "tamper")  # control: good pack opens
        # Flip the last byte of each section body (digest-covered).
        for i in range(4):
            b = i * TOC_ENTRY
            off, ln = get_u64le(raw, TOC_BASE + b + 8), get_u64le(raw, TOC_BASE + b + 16)
            with self.assertRaises(CorruptError, msg="section %d flip accepted" % i):
                open_pack(flip_byte(raw, off + ln - 1))
        # WAY table corruptions.
        woff = get_u64le(raw, TOC_BASE + 1 * TOC_ENTRY + 8)
        for name, pos, fmt, val in (("nways-2", 0, "<I", 2), ("abi-skew", 4, "<I", 2),
                                    ("flags-nonzero", 8, "<I", 1),
                                    ("row-code-4", 16, "<I", 4)):
            with self.assertRaises(CorruptError, msg="way " + name + " accepted"):
                open_pack(patch(raw, woff + pos, struct.pack(fmt, val)))

    def test_dependency_closure_failures(self) -> None:
        raws = _dag_corpus()
        packs = [open_pack(r) for r in raws.values()]
        # Unknown provider.
        ghost = open_pack(build_unit("ghost", [hashlib.sha256(b"missing").digest()]))
        with self.assertRaises(CorruptError) as ctx:
            resolve_packs(packs + [ghost])
        self.assertIn("unknown unit dependency", str(ctx.exception))
        # Duplicate unit id.
        with self.assertRaises(CorruptError) as ctx:
            resolve_packs(packs + [open_pack(build_unit("base", []))])
        self.assertIn("duplicate unit", str(ctx.exception))
        # ABI skew.
        skew_abi = (hashlib.sha256(b"other-wire").digest(),
                    hashlib.sha256(b"call").digest(), hashlib.sha256(b"rts").digest(),
                    1, 8, 1)
        skew = open_pack(build_unit("skew", [], abi=skew_abi))
        with self.assertRaises(CorruptError) as ctx:
            resolve_packs(packs + [skew])
        self.assertIn("ABI skew", str(ctx.exception))
        # Three-cycle.
        x = build_unit("x3", [hashlib.sha256(b"z3").digest()])
        y = build_unit("y3", [hashlib.sha256(b"x3").digest()])
        z = build_unit("z3", [hashlib.sha256(b"y3").digest()])
        with self.assertRaises(CorruptError) as ctx:
            resolve_packs([open_pack(r) for r in (x, y, z)])
        self.assertIn("cyclic unit dependency", str(ctx.exception))

    def test_no_variant_hangs_or_escapes(self) -> None:
        """Every refusal is a ``CorruptError``; nothing else escapes."""
        raw = build_unit("escape", [])
        start = time.monotonic()
        for idx in range(200):
            pos = (idx * 7919) % len(raw)
            bad = flip_byte(raw, pos, (idx % 255) + 1)
            try:
                open_pack(bad)
            except CorruptError:
                pass
            except Exception as exc:  # noqa: BLE001 -- the test asserts none escape
                self.fail("unmodelled %r escaped on variant %d" % (exc, idx))
        self.assertLess(time.monotonic() - start, 10.0)


if __name__ == "__main__":
    unittest.main()
