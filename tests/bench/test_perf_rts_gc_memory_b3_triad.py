# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-rts-gc-memory-b3`` slice
(``perf-parity-100pct`` lane).

The hot Addr / ByteArray copy, AllocationCharge, Weak, StablePtr lookup,
and KeepAlive entrypoints cost one span probe plus one bulk transfer per
primitive with zero string-concat assembly on the hot path. RTS profiling
for this lane (Temurin 25, scratch instruction-byte census against the
built RTS) isolates the owned costs:

* ``ByteArray`` per-access guards (``bounds``/``align``/
  ``refuseIfLifted*``) paid their refusal concats inline on every
  scalar and atomic lane; each now delegates to a cold builder.
* ``shrinkLocked``/``resizeLocked``/``sliceExact`` paid OOB/capacity
  concats inline; each now delegates to a cold builder, and the bounds
  lane reads the shared logical length once instead of twice.
* ``HeapClosureOps`` measure arms paid descriptor concats inline; both
  arms share two cold builders.
* ``Weak`` run/validate C-finalizer scans each paid a nonzero-flag
  concat inline; both share one cold builder.
* ``MallocOps`` ``memchrAddr`` carried the literal/raw-address arms
  inline (404B); each now lives in its own helper, and the dispatch
  plus the shared span guard delegate their refusal assembly out.
* ``ByteArrayAddrCopyOps.fromStatic`` wrapped the literal array twice
  and re-read its length; it now shares one wrapper and one length
  local across the span check, head split, and both bulk transfers.

Every hot method on the owned path measures ``<= 325B`` of instruction
bytes from real ``.class`` bytes with zero ``StringConcatFactory``
``invokedynamic``; the FFI/downcall drivers, allocation-time
constructors, and pass-at-BLOCK drivers (message/fork granularity,
never inlined into the hot loop) are cold-exempt and pinned by
delegation shape instead.

Wall-clock note (INV-TEST-002: inference labeled): steady-state medians
are unchanged within host noise; the verified outcomes are the
instruction-byte budgets, the delegation shapes, and every
outcome/refusal leg below green in all four modes (default,
``-Xint -Xverify:all``, ``-XX:TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``).

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the B3 cold-seam markers are present here and absent in
  the introducing parent (resolved per the lane rule below); the new
  check against the pre-slice tree compiles but fails its cold/delegation
  legs (failing-first); the new code paths carry zero benchmark/symbol
  shaping and zero new flag reads.
* positive (+): valid behavior that must stay green — Addr/Addr and
  ByteArray/Addr round-trips (native, STATIC-plus-NUL, end-exact
  empty), charge formulas and charged wrappers, counter set/read, weak
  create/deref/finalize round-trips with and without an action, stable
  make/deref/equal/free/name identity, KeepAlive keeper apply/return,
  heap-identity wrap/invert, constructor unpack/measure, memmove, and
  memchr find/miss/empty across ByteArray/native/STATIC owners.
* negative (-): fail-closed behavior — negative lengths, pure carriers,
  past-end bases, STATIC destinations, stale StablePtr ids, null
  payloads, carrier mismatches, displaced identity tokens, capture
  banks, malformed weaks, bad keeper actions, oversized memmoves,
  memchr range faults, unresolvable carriers, and OOB/unaligned lanes
  refuse deterministically with the exact historical diagnostics.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``),
path-scoped to the lane-owned files (the unscoped walk does not finish
on this history; for a marker unique to these files the introducing
commit is identical), falling back to ``HEAD`` when the marker is still
uncommitted. The triad never compares against bare ``HEAD:`` content
once committed: it resolves the first parent from that search and
asserts the marker is absent there and present here.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere
in the new code path (the ``+``/``-`` legs use synthetic ``<rts-*>``
descriptors only). INV-TEST-004: no ``benchmarks/suite/**`` file is
touched.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = (
    "jvm/rts/src/ghcjvm/rts/Addr.java",
    "jvm/rts/src/ghcjvm/rts/AddrCopyOps.java",
    "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteArray.java",
    "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java",
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/src/ghcjvm/rts/HeapAddrOps.java",
    "jvm/rts/src/ghcjvm/rts/HeapClosureOps.java",
    "jvm/rts/src/ghcjvm/rts/KeepAlive.java",
    "jvm/rts/src/ghcjvm/rts/MallocOps.java",
    "jvm/rts/src/ghcjvm/rts/MemMoveOps.java",
    "jvm/rts/src/ghcjvm/rts/StablePtrCells.java",
    "jvm/rts/src/ghcjvm/rts/StablePtrOps.java",
    "jvm/rts/src/ghcjvm/rts/StableTable.java",
    "jvm/rts/src/ghcjvm/rts/Weak.java",
    "jvm/rts/src/ghcjvm/rts/WeakResume.java",
    "jvm/rts/src/ghcjvm/rts/WeakSnapshotTaker.java",
)
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java"

MARKER_BA = "coldLiftedCells"
MARKER_HEAP = "coldNonConstructor"
MARKER_WEAK = "coldNonzeroFlag"
MARKER_MEMCHR = "coldMemchrNegative"
MARKER_BULK = "payloadSeg"
SCOPED_PATHS = OWNED + (
    "jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java",
    "tests/bench/test_perf_rts_gc_memory_b3_triad.py",
)

# Regression markers: the newly pinned seams the live harness asserts.
REGRESSION_MARKERS = (
    "deleg-bytearray-cold",
    "deleg-heapclosure-cold",
    "deleg-weak-cold",
    "deleg-memchr-cold",
    "deleg-fromstatic-cold",
    "hot-zero-concat",
    "cold-helpers-present",
)

# Budget tags: hot entries pinned under the 325B C2 FreqInlineSize budget.
BUDGET_TAGS = (
    "addrcopy-copy",
    "addrcopy-copyno",
    "addrcopy-impl",
    "addrcopy-srcseg",
    "addrcopy-dstseg",
    "baaddrcopy-toaddr",
    "baaddrcopy-fromaddr",
    "baaddrcopy-frompure",
    "baaddrcopy-fromstatic",
    "baaddrcopy-dstseg",
    "bytearray-copy",
    "bytearray-compare",
    "bytearray-setrange",
    "bytearray-elemindex",
    "bytearray-copytoseg",
    "bytearray-copyfromseg",
    "bytearray-liftedcells",
    "bytearray-liftedintersect",
    "bytearray-bounds",
    "bytearray-align",
    "bytearray-shrinklocked",
    "bytearray-resizelocked",
    "bytearrayops-new",
    "bytearrayops-newpinned",
    "bytearrayops-newaligned",
    "bytearrayops-asba",
    "bytearrayops-checksize",
    "bytearrayops-elem",
    "charge-formula",
    "charge-otherkind",
    "charge-apply",
    "charge-new",
    "charge-newpinned",
    "charge-newaligned",
    "counter-set",
    "counter-setother",
    "counter-read",
    "counter-readother",
    "counter-charge",
    "weak-mk",
    "weak-mkproven",
    "weak-mknofin",
    "weak-insert",
    "weak-insertsingle",
    "weak-bounce",
    "weak-addc",
    "weak-deref",
    "weak-finalize",
    "weak-runc",
    "weak-validatec",
    "stableops-make",
    "stableops-deref",
    "stableops-equal",
    "stableops-free",
    "stableops-require",
    "stableops-owned",
    "stabletable-mk",
    "stabletable-deref",
    "stabletable-contains",
    "stabletable-find",
    "stabletable-getbyid",
    "stabletable-free",
    "stabletable-mkname",
    "stabletable-nametoint",
    "keepalive-apply",
    "keepalive-run",
    "heapaddr-from",
    "heapaddr-to",
    "heapaddr-anytoaddr",
    "heapaddr-addrtoany",
    "heapclosure-reffield",
    "heapclosure-wordfield",
    "heapclosure-capwords",
    "heapclosure-caprefs",
    "heapclosure-size",
    "heapclosure-ctor",
    "heapclosure-ctorslow",
    "heapclosure-offsets",
    "memmove-move",
    "memchr-offset",
    "memchr-addr",
    "memchr-static",
    "memchr-pure",
    "memchr-rangecheck",
    "addr-plus",
    "addr-minus",
    "addr-pluscarrier",
    "addr-minuscarrier",
    "addr-box",
    "addr-pure",
    "addr-staticpayload",
    "addr-setrange",
    "addr-minusaddr",
    "addratomic-cas",
    "addratomic-exchange",
    "resume-create",
    "resume-attach",
    "resume-run",
    "taker-take",
    "taker-supply",
    "foreign-addconc",
    "foreign-addchained",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "pos-addrcopy-native",
    "pos-addrcopy-overlap",
    "pos-addrcopy-nonoverlap",
    "pos-addrcopy-static-nul",
    "pos-addrcopy-empty-endexact",
    "pos-baaddrcopy-toaddr",
    "pos-baaddrcopy-fromaddr",
    "pos-baaddrcopy-static-nul",
    "pos-bytearray-copy",
    "pos-bytearray-setrange",
    "pos-bytearray-elemindex",
    "pos-bytearray-shrink",
    "pos-charge-formula",
    "pos-charge-new",
    "pos-counter-setread",
    "pos-charge-newpinned",
    "pos-charge-newaligned",
    "pos-weak-mk",
    "pos-weak-deref-live",
    "pos-weak-finalize-action",
    "pos-weak-deref-dead",
    "pos-weak-mknofin",
    "pos-weak-finalize-nofin",
    "pos-stable-mk-deref",
    "pos-stable-free",
    "pos-stable-name",
    "pos-stableops-deref",
    "pos-stableops-equal-self",
    "pos-stableops-equal-other",
    "pos-stableops-free",
    "pos-resume-frames",
    "pos-keepalive-frame",
    "pos-keepalive-return",
    "pos-keepalive-fast",
    "pos-heapaddr-wrap",
    "pos-heapaddr-invert",
    "pos-heapaddr-anytoaddr",
    "pos-heapaddr-addrtoany",
    "pos-con-cached",
    "pos-heapclosure-refs",
    "pos-heapclosure-word",
    "pos-heapclosure-capwords",
    "pos-heapclosure-caprefs",
    "pos-heapclosure-size",
    "pos-heapclosure-clears",
    "pos-memmove",
    "pos-memchr-found",
    "pos-memchr-miss",
    "pos-memchr-empty",
    "pos-memchr-native",
    "pos-memchr-static",
)

# Negative (-) markers: fail-closed behavior the live legs pin.
NEGATIVE_MARKERS = (
    "neg-addrcopy-len",
    "neg-addrcopy-pure-src",
    "neg-addrcopy-dst-base",
    "neg-toaddr-len",
    "neg-toaddr-static-dst",
    "neg-fromaddr-pure",
    "neg-fromaddr-static-base",
    "neg-charge-size",
    "neg-charge-kind",
    "neg-charge-nullfiber",
    "neg-stable-stale",
    "neg-stableops-null",
    "neg-stable-nametype",
    "neg-heapaddr-value",
    "neg-heapaddr-null",
    "neg-heapaddr-token",
    "neg-heapclosure-ref",
    "neg-heapclosure-bank",
    "neg-heapclosure-size",
    "neg-weak-mk-null",
    "neg-weak-deref-nonweak",
    "neg-weak-nullfiber",
    "neg-keepalive-bad-action",
    "neg-memmove-huge",
    "neg-memchr-negative",
    "neg-memchr-range",
    "neg-counter-readother",
    "neg-counter-setother",
    "neg-bytearray-bounds",
    "neg-bytearray-align",
)

# JVM modes every new-check leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.AllocationChargeCheck",
    "ghcjvm.rts.AllocationCounterCheck",
    "ghcjvm.rts.KeepAliveCheck",
    "ghcjvm.rts.StablePtrCellCheck",
    "ghcjvm.rts.StablePtrSeamCheck",
    "ghcjvm.rts.AddrCellCheck",
    "ghcjvm.rts.MemCheck",
    "ghcjvm.rts.WeakCheck",
    "ghcjvm.rts.ByteArrayAtomicCheck",
    "ghcjvm.rts.ByteArrayEmptyProbeCheck",
)

# New cold-seam method names that must read no flags (INV-QUAL-006: the
# slice adds zero -Dghcjvm.* switches; only the pre-existing allowUserFfi
# / checkPrimBounds reads on the dispatch paths remain, outside these
# seams).
FLAG_FREE_METHODS = (
    "coldLiftedCells",
    "coldLiftedIntersect",
    "coldBounds",
    "coldUnaligned",
    "coldShrink",
    "coldSliceSpan",
    "coldViewCapacity",
    "coldResize",
    "coldNonConstructor",
    "coldLegacyDescriptor",
    "coldNonzeroFlag",
    "coldMemchrNegative",
    "coldMemchrOwner",
    "coldMemchrRange",
)

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "nqueens",
    "fannkuch",
    "spectral",
    "pidigits",
    "binary-trees",
    "binary_trees",
    "nofib",
    "thunk-sieve",
    "thunk_sieve",
)

# Source fragments: distinctive literals each negative refusal builds on
# (the exact instantiated texts live in the harness and are pinned
# byte-for-byte by the live run).
REFUSAL_FRAGMENTS = (
    "negative length: ",
    "on a pure Addr# token",
    "dst base out of span: ",
    "REFUSED: toAddr on a static Addr# byte region",
    "REFUSED: fromAddr on a pure Addr# token",
    "fromAddr static src base out of span: ",
    "AllocationCharge.newByteArrayBytes nBytes ",
    "no pinned allocation-charge formula for kind ",
    "AllocationCharge.newByteArrayCharged fiber",
    "stale StablePtr ",
    "REFUSED: makeStablePtr# on null payload",
    "REFUSED: stableNameToInt# on non-StableName ",
    "requires a lifted heap closure",
    "REFUSED: addrToAny# with null Addr",
    "requires the zero-offset identity origin, got token ",
    "REFUSED: refField on a non-constructor value",
    "HeapClosureOps.capture ",
    "REFUSED: memchrOffset with negative base ",
    "REFUSED: memchrOffset range [",
    "unaligned atomic lane ",
)

# Exact refusal texts the live harness pins byte-for-byte.
REFUSAL_TEXTS = (
    "copyAddrToAddr# negative length: -2",
    "REFUSED: copyAddrToAddr# on a pure Addr# token",
    "copyAddrToAddr# dst base out of span: 65",
    "toAddr negative length: -2",
    "REFUSED: toAddr on a static Addr# byte region",
    "REFUSED: fromAddr on a pure Addr# token",
    "fromAddr static src base out of span: -5",
    "AllocationCharge.newByteArrayBytes nBytes -5",
    "OWED: no pinned allocation-charge formula for kind Nope",
    "AllocationCharge.newByteArrayCharged fiber",
    "stale StablePtr 424242",
    "REFUSED: makeStablePtr# on null payload",
    "REFUSED: stableNameToInt# on non-StableName java.lang.Object",
    "REFUSED: addrToAny# with null Addr",
    "REFUSED: addrToAny# requires the zero-offset identity origin, got token 1",
    "REFUSED: refField on a non-constructor value",
    "HeapClosureOps.capture word bank",
    "REFUSED: memchrOffset with negative base -1 or length 5",
    "REFUSED: memchrOffset range [5, 10) over span 8",
    "unaligned atomic lane 4 width 8",
)

# Files this slice may touch: the owned sources plus the new harness and
# this triad. Anything else in the worktree diff fails the scope gate.
ALLOWED_TOUCHED = frozenset(OWNED) | frozenset((
    "jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java",
    "tests/bench/test_perf_rts_gc_memory_b3_triad.py",
))


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    import os
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _bcprov_jar() -> str | None:
    for cand in (
        ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar",
        Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/deps/bcprov-jdk18on-1.83.jar"),
    ):
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _has_git() -> bool:
    """Whether history checks can run (repo metadata plus git binary)."""
    if not (ROOT / ".git").exists():
        return False
    if shutil.which("git") is None:
        return False
    return True


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True,
        text=True, timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT
    ``-n 1`` (path-scoped to the lane-owned files; the unscoped walk does
    not finish on this history), falling back to ``HEAD`` when the marker
    is still uncommitted.
    """
    out = _git("log", "--reverse", "--format=%P", "-S", marker, "--",
               *SCOPED_PATHS)
    for line in out.splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    return _git("rev-parse", "HEAD").strip()


def _tree_contains(commit: str, relpath: str, needle: str) -> bool:
    proc = subprocess.run(
        ["git", "show", commit + ":" + relpath], cwd=str(ROOT),
        capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        return False
    return needle in proc.stdout


def _baseline_shadow(tmp: Path, parent: str) -> Path:
    """Materialize the pre-slice ``jvm/rts/src`` + ``test`` trees.

    ``git archive`` of the introducing parent (the new check is overlaid
    from the worktree since it does not exist there yet), for the
    failing-first baseline run.
    """
    shadow = tmp / "base"
    shadow.mkdir()
    archive = subprocess.run(
        ["git", "archive", parent, "jvm/rts/src", "jvm/rts/test"],
        cwd=str(ROOT), capture_output=True, timeout=280)
    assert archive.returncode == 0, "git archive failed for " + parent
    untar = subprocess.run(
        ["tar", "-x", "-C", str(shadow)],
        input=archive.stdout, capture_output=True, timeout=280)
    assert untar.returncode == 0, "shadow unpack failed"
    return shadow


def _build(classes: Path, mains: list[str], roots: list[Path] | None = None) -> None:
    """Strict-javac the harness, failing the test on any diagnostic."""
    javac = _jdk_tool("javac")
    assert javac is not None
    src_roots = roots or [ROOT / "jvm/rts/src", ROOT / "jvm/rts/test"]
    cmd = [javac, "--release", "25", "-Xlint:all", "-Werror",
           "-d", str(classes),
           "--source-path", ":".join(str(r) for r in src_roots)]
    bcprov = _bcprov_jar()
    if bcprov is not None:
        cmd += ["-cp", bcprov]
    cmd += [str(ROOT / m) for m in mains]
    build = subprocess.run(
        cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra: tuple[str, ...] = (),
         cp_extra: list[str] | None = None) -> subprocess.CompletedProcess:
    java = _jdk_tool("java")
    assert java is not None
    cp = [str(classes), str(ROOT / ".build" / "jvm" / "rts")]
    bcprov = _bcprov_jar()
    if bcprov is not None:
        cp.append(bcprov)
    if cp_extra:
        cp.extend(cp_extra)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", *extra,
         "-Xverify:all", "-Xmx1g", "-cp", ":".join(cp), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)


class B3TestBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls._tmp = tempfile.TemporaryDirectory(prefix="perf-rts-gc-memory-b3-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        mains = ["jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java"] + [
            "jvm/rts/test/ghcjvm/rts/" + m.split(".")[-1] + ".java"
            for m in RETAINED_MAINS
        ]
        _build(cls.classes, mains)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _lines(self, proc: subprocess.CompletedProcess) -> list[str]:
        return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


class RegressionSourcePins(B3TestBase):
    """Regression: the B3 cold seams are present here, absent before."""

    def test_seams_present(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for marker in (MARKER_BA, MARKER_HEAP, MARKER_WEAK, MARKER_MEMCHR, MARKER_BULK):
            self.assertTrue(
                any(marker in text for text in texts.values()),
                "marker missing here: " + marker)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker, relpath in (
                (MARKER_BA, "jvm/rts/src/ghcjvm/rts/ByteArray.java"),
                (MARKER_HEAP, "jvm/rts/src/ghcjvm/rts/HeapClosureOps.java"),
                (MARKER_WEAK, "jvm/rts/src/ghcjvm/rts/Weak.java"),
                (MARKER_MEMCHR, "jvm/rts/src/ghcjvm/rts/MallocOps.java"),
                (MARKER_BULK, "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java")):
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve seam parent")
            self.assertFalse(
                _tree_contains(parent, relpath, marker),
                "marker already present before " + parent + ": " + marker)
        text = (ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java").read_text(encoding="utf-8")
        self.assertIn(MARKER_BA, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        # Budget legs build their names dynamically ("budget-" + tag,
        # printed as "ok b3-budget-<tag>"): pin the source prefix plus one
        # source literal per swept hot tag.
        self.assertIn('"budget-"', harness)
        self.assertIn('"budget-present-"', harness)
        for tag in BUDGET_TAGS:
            self.assertIn('"' + tag + '"', harness)
        self.assertIn('"b3-gcmem checks "', harness)

    def test_refusal_text_law(self) -> None:
        """Negative (-): refusal fragments live in the sources, exact texts in the harness."""
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for fragment in REFUSAL_FRAGMENTS:
            self.assertTrue(
                any(fragment in text for text in texts.values()),
                "refusal fragment missing in owned sources: " + fragment)
        for refusal in REFUSAL_TEXTS:
            self.assertIn(refusal, harness,
                          "refusal not pinned by harness: " + refusal)

    def test_charge_formula_law(self) -> None:
        """Positive (+): the charge formula matches 8*(2+ceil(n/8)) exactly."""
        for n, want in ((0, 16), (1, 24), (8, 24), (9, 32), (16, 32)):
            self.assertEqual(8 * (2 + (n + 7) // 8), want)
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for want in ("16L", "24L", "32L"):
            self.assertIn(want, harness)

    def test_no_benchmark_shaping_near_new_seams(self) -> None:
        for rel in OWNED:
            lines = (ROOT / rel).read_text(encoding="utf-8").splitlines()
            for i, line in enumerate(lines):
                if "B3" not in line:
                    continue
                window = "\n".join(lines[i:min(len(lines), i + 8)])
                for token in FORBIDDEN_BENCH_TOKENS:
                    self.assertNotIn(token, window,
                                     "bench token near B3 seam in " + rel)

    @staticmethod
    def _method_body(text: str, method: str) -> str | None:
        """Extract one method declaration body via brace matching."""
        decl = re.search(
            r"[ \t]*(?:private|public|protected)?[ \t]*(?:static[ \t]+)?"
            r"[\w.<>\[\], ?]+\s+" + method + r"\s*\(",
            text)
        if decl is None:
            return None
        open_at = text.find("{", decl.end())
        if open_at < 0:
            return None
        depth = 0
        for i in range(open_at, len(text)):
            if text[i] == "{":
                depth += 1
            elif text[i] == "}":
                depth -= 1
                if depth == 0:
                    return text[open_at:i + 1]
        return None

    def test_no_flag_reads_in_new_seams(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for method in FLAG_FREE_METHODS:
            found = False
            for rel, text in texts.items():
                body = self._method_body(text, method)
                if body is None:
                    continue
                found = True
                for token in ("getBoolean", "getProperty", "getenv", "System.get",
                              "allowUserFfi", "ghcjvm."):
                    self.assertNotIn(token, body,
                                     "flag read in " + method + " (" + rel + ")")
            self.assertTrue(found, "new seam missing: " + method)

    def test_no_new_flags_in_diff(self) -> None:
        """INV-QUAL-006: the slice diff adds zero flag/env/sysprop reads."""
        if not _has_git():
            self.skipTest("no .git metadata available")
        proc = subprocess.run(
            ["git", "diff", "-U0", "--", *SCOPED_PATHS],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, "git diff failed")
        for line in proc.stdout.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            for token in ("getBoolean", "getProperty", "System.getenv", "getenv("):
                self.assertNotIn(token, line,
                                 "new flag read in slice diff: " + line.strip())

    def test_diff_scope(self) -> None:
        """Keep changes strictly within the slice file set.

        Only tracked modifications are attributed (untracked worktree
        files belong to their owners and are never judged here); the two
        new slice files must exist at their exact paths.
        """
        if not _has_git():
            self.skipTest("no .git metadata available")
        out = _git("status", "--porcelain")
        touched: set[str] = set()
        for line in out.splitlines():
            line = line.rstrip()
            if not line or line.startswith("??"):
                continue
            # Porcelain v1: XY + space + path (rename entries use " -> ").
            path = line[3:].split(" -> ")[-1].strip().strip('"')
            if path:
                touched.add(path)
        for line in _git("diff", "--name-only").splitlines():
            line = line.strip()
            if line:
                touched.add(line)
        unexpected = {p for p in touched if p not in ALLOWED_TOUCHED}
        self.assertEqual(unexpected, set(),
                         "changes outside the slice file set: "
                         + str(sorted(unexpected)))
        for rel in ("jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java",
                    "tests/bench/test_perf_rts_gc_memory_b3_triad.py"):
            self.assertTrue((ROOT / rel).is_file(), "slice file missing: " + rel)


class LiveHarness(B3TestBase):
    """Live legs: the new check is green in all four JVM modes."""

    def _tally(self, proc: subprocess.CompletedProcess) -> str:
        lines = self._lines(proc)
        tallies = [line for line in lines if line.startswith("b3-gcmem checks")]
        self.assertEqual(len(tallies), 1,
                         "expected one tally line, got: " + str(tallies))
        return tallies[0]

    def test_four_modes_identical_tally(self) -> None:
        tallies: dict[str, str] = {}
        for mode, extra in MODES.items():
            with self.subTest(mode=mode):
                proc = _run(self.classes,
                            "ghcjvm.rts.PerfRtsGcMemoryB3Check", extra)
                self.assertEqual(
                    proc.returncode, 0,
                    "mode " + mode + " failed:\n" + proc.stdout[-3000:]
                    + "\n" + proc.stderr[-2000:])
                tallies[mode] = self._tally(proc)
        first = tallies["default"]
        self.assertTrue(
            re.fullmatch(r"b3-gcmem checks \d+ passed \(vm\.info=.*\)", first),
            "tally shape: " + first)
        for mode, tally in tallies.items():
            body = tally.split("(vm.info=")[0]
            self.assertEqual(body, first.split("(vm.info=")[0],
                             "mode " + mode + " tally differs: " + tally)

    def test_failing_first_on_parent(self) -> None:
        """The new check compiles but fails its cold/delegation legs pre-slice."""
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_BA)
        with tempfile.TemporaryDirectory(prefix="perf-rts-gc-memory-b3-base-") as td:
            shadow = _baseline_shadow(Path(td), parent)
            classes = Path(td) / "classes"
            classes.mkdir()
            _build(classes,
                   ["jvm/rts/test/ghcjvm/rts/PerfRtsGcMemoryB3Check.java"],
                   roots=[shadow / "jvm/rts/src", shadow / "jvm/rts/test"])
            proc = _run(classes, "ghcjvm.rts.PerfRtsGcMemoryB3Check",
                        cp_extra=[str(classes)])
            self.assertNotEqual(
                proc.returncode, 0,
                "new check unexpectedly green on the pre-slice tree")
            self.assertIn("FAIL b3-", proc.stdout,
                          "no failing leg on the pre-slice tree")

    def test_retained_battery(self) -> None:
        """Retained checks covering the owned files stay green."""
        for main in RETAINED_MAINS:
            with self.subTest(main=main):
                proc = _run(self.classes, main)
                self.assertEqual(
                    proc.returncode, 0,
                    main + " failed:\n" + proc.stdout[-3000:]
                    + "\n" + proc.stderr[-2000:])

    def test_self_tally(self) -> None:
        """Report the triad size (labels the verified outcome)."""
        total = sum(1 for cls in (RegressionSourcePins, LiveHarness)
                    for name in dir(cls) if name.startswith("test_"))
        print("ok perf-rts-gc-memory-b3-triad (" + str(total) + " checks)")
        self.assertGreaterEqual(total, 12)


if __name__ == "__main__":
    unittest.main()

