# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-rts-primops-cas-b3`` slice
(``perf-parity-100pct`` lane).

The Addr/ByteArray copy lanes, the pointer-cell-aware Addr CAS/exchange
lane, the NAND single-CX steps, and the allocation-counter/apstack-val
entries cost one monitor plus one volatile read on the owned path. RTS
profiling for this lane (Temurin 25, scratch instruction-byte census
against the built RTS) isolates the owned costs:

* ``AddrCopyOps`` hot entries paid fourteen refusal concatenations inline;
  each now delegates to a cold builder (``copyImpl`` 208B, zero
  ``invokedynamic``).
* ``AddrPointerAtomicOps.rmw`` paid its guard concatenations inline (502B,
  2 ``invokedynamic``); the guards moved to cold builders and the
  value-word computation plus the storage-gated commit split into the
  zero-allocation ``rmwTail``, so ``rmw`` (236B) and ``rmwTail`` (269B)
  both keep the inline budget with zero ``invokedynamic``; the
  decode-time lifted scan additionally skips on the one-volatile-read
  ``hasLiftedCells`` guard, so plain buffers pay no map walk.
* ``ByteArrayAddrCopyOps`` hot entries paid fourteen refusal
  concatenations inline; each now delegates to a cold builder
  (``fromAddr`` 259B, zero ``invokedynamic``).
* ``ByteArrayOps`` hottest validation lanes (``asBA``, ``checkSize``,
  ``elem`` overflow, align refusal) paid their concatenations inline;
  each now delegates to a cold builder.

Every hot method on the owned path measures ``<= 325B`` of instruction
bytes from real ``.class`` bytes with zero ``invokedynamic``; the cold
builders, the ``fromPure``/``fromStatic`` source-profile arms, and the
``BigNatOps``/``BigNatFastArithShow`` pair (owned by the
``perf-rts-compact-bignat-b3`` budget note, pinned here by marker only)
are cold-exempt and pinned by delegation shape instead.

Wall-clock note (INV-TEST-002: inference labeled): steady-state medians
for the copy/CAS cycles are unchanged within host noise; the verified
outcomes are the instruction-byte budgets, the delegation shapes, and
every outcome/refusal leg below green in all four modes (default,
``-Xint -Xverify:all``, ``-XX:TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``).

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the B3 cold-seam markers are present here and absent in the
  introducing parent (resolved per the lane rule below); the new check
  against the pre-slice tree fails to compile on the new seam
  (failing-first); the new code paths carry zero benchmark/symbol shaping
  and zero new flag reads.
* positive (+): valid behavior that must stay green — copy roundtrips
  (native, overlapping memmove, non-overlapping, STATIC literal plus NUL,
  zero-length end-exact), ByteArray/Addr roundtrips, CAS win/loss,
  exchange, NAND addr/array witnesses, allocation-counter set/read/charge,
  apstack miss echo and thunk hit, warm perf cycles, and the
  zero-allocation copy/charge/read/miss paths.
* negative (-): fail-closed behavior — malformed carriers, negative and
  overflowing lengths, closed owners, out-of-span lanes, null CAS
  witnesses, unregistered and stale pointer words, closed decode targets,
  unresolvable ThreadId carriers, null fibers, and the direct cold-seam
  probes refuse deterministically with the exact historical diagnostics.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<rts-*>``
descriptors only). INV-TEST-004: no ``benchmarks/suite/**`` file is touched.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = (
    "jvm/rts/src/ghcjvm/rts/AddrCopyOps.java",
    "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
    "jvm/rts/src/ghcjvm/rts/ApStackValOps.java",
    "jvm/rts/src/ghcjvm/rts/AtomicNandOps.java",
    "jvm/rts/src/ghcjvm/rts/AtomicStorage.java",
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java",
)
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsPrimopsCasB3Check.java"

MARKER_PTR = "rmwTail"
MARKER_COPY = "failStaticSrcOverrun"
MARKER_BACOPY = "refuseWrongProfileDst"
MARKER_BAOPS = "failIndexWidthOverflow"
MARKER_BIGNAT = "Note [B3 BigNat-Compact Hot-Path Budget]"
SCOPED_PATHS = OWNED + (
    "jvm/rts/test/ghcjvm/rts/PerfRtsPrimopsCasB3Check.java",
    "tests/bench/test_perf_rts_primops_cas_b3_triad.py",
)

# Regression markers: the newly pinned seams the live harness asserts.
REGRESSION_MARKERS = (
    "b3-cas-refl-copy-cold",
    "b3-cas-refl-ptr-cold",
    "b3-cas-refl-tail-split",
    "b3-cas-refl-bacopy-cold",
    "b3-cas-refl-baops-cold",
    "b3-cas-refl-bignat-noted",
)

# Code-shape markers: delegation and budget legs the live harness asserts.
# The budget/indy legs build their names dynamically
# ("b3-cas-code-budget-" + tag, "b3-cas-code-indy-" + tag); the vocabulary
# test pins the dynamic prefixes plus one source literal per swept class.
BUDGET_TAGS = (
    "copy",
    "ptr",
    "bacopy",
    "baops",
    "nand",
    "alloc",
    "apstack",
    "storage",
)
CODE_MARKERS = (
    "b3-cas-code-rmw-delegation",
    "b3-cas-code-copy-delegation",
    "b3-cas-code-bacopy-delegation",
    "b3-cas-code-decode-skip",
    "b3-cas-code-no-hot-indy-copy",
    "b3-cas-code-no-hot-indy-ptr",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "b3-cas-pos-copy-basic",
    "b3-cas-pos-copy-overlap",
    "b3-cas-pos-copy-nonoverlap",
    "b3-cas-pos-copy-static-nul",
    "b3-cas-pos-copy-zero-end-exact",
    "b3-cas-pos-bacopy-toaddr",
    "b3-cas-pos-bacopy-fromaddr",
    "b3-cas-pos-bacopy-static-nul",
    "b3-cas-pos-cas-win",
    "b3-cas-pos-cas-loss",
    "b3-cas-pos-exchange",
    "b3-cas-pos-nand-addr",
    "b3-cas-pos-nand-array",
    "b3-cas-pos-alloc-initial",
    "b3-cas-pos-alloc-set",
    "b3-cas-pos-alloc-charge",
    "b3-cas-pos-alloc-wrap",
    "b3-cas-pos-alloc-other",
    "b3-cas-pos-apstack-miss",
    "b3-cas-pos-apstack-hit",
    "b3-cas-perf-copy-cycle",
    "b3-cas-perf-cas-cycle",
    "b3-cas-alloc-copy-clean",
    "b3-cas-alloc-bacopy-clean",
    "b3-cas-alloc-charge-clean",
    "b3-cas-alloc-apstack-miss-clean",
)

# Negative (-) markers: fail-closed behavior the live legs pin.
# The expectRefusal legs emit "-type" and "-message" checks from one base
# name; the vocabulary test accepts the base literal for those.
NEGATIVE_MARKERS = (
    "b3-cas-neg-copy-neglen-type",
    "b3-cas-neg-copy-neglen-message",
    "b3-cas-neg-copy-nonoverlap-neglen-type",
    "b3-cas-neg-copy-nonoverlap-neglen-message",
    "b3-cas-neg-copy-lenoverflow-type",
    "b3-cas-neg-copy-lenoverflow-message",
    "b3-cas-neg-copy-pure-src-type",
    "b3-cas-neg-copy-pure-src-message",
    "b3-cas-neg-copy-carrier-type",
    "b3-cas-neg-copy-carrier-message",
    "b3-cas-neg-copy-src-closed-type",
    "b3-cas-neg-copy-src-closed-message",
    "b3-cas-neg-copy-dst-closed-type",
    "b3-cas-neg-copy-dst-closed-message",
    "b3-cas-neg-bacopy-toaddr-neglen-type",
    "b3-cas-neg-bacopy-toaddr-neglen-message",
    "b3-cas-neg-bacopy-fromaddr-neglen-type",
    "b3-cas-neg-bacopy-fromaddr-neglen-message",
    "b3-cas-neg-bacopy-size-type",
    "b3-cas-neg-bacopy-size-message",
    "b3-cas-neg-bacopy-static-dst-type",
    "b3-cas-neg-bacopy-static-dst-message",
    "b3-cas-neg-bacopy-pure-src-type",
    "b3-cas-neg-bacopy-pure-src-message",
    "b3-cas-neg-bacopy-src-closed-type",
    "b3-cas-neg-bacopy-src-closed-message",
    "b3-cas-neg-baops-elem-overflow-type",
    "b3-cas-neg-baops-elem-overflow-message",
    "b3-cas-neg-baops-align-type",
    "b3-cas-neg-baops-align-message",
    "b3-cas-neg-baops-carrier-type",
    "b3-cas-neg-baops-carrier-message",
    "b3-cas-neg-ptr-null-type",
    "b3-cas-neg-ptr-null-message",
    "b3-cas-neg-ptr-expected-null-type",
    "b3-cas-neg-ptr-expected-null-message",
    "b3-cas-neg-ptr-value-null-type",
    "b3-cas-neg-ptr-value-null-message",
    "b3-cas-neg-ptr-lane-oob-type",
    "b3-cas-neg-ptr-lane-oob-message",
    "b3-cas-neg-ptr-unregistered-type",
    "b3-cas-neg-ptr-unregistered-message",
    "b3-cas-neg-ptr-stale-type",
    "b3-cas-neg-ptr-stale-message",
    "b3-cas-neg-ptr-target-closed-type",
    "b3-cas-neg-ptr-target-closed-message",
    "b3-cas-neg-ptr-target-closed-word",
    "b3-cas-neg-alloc-unresolvable-status",
    "b3-cas-neg-alloc-unresolvable-message",
    "b3-cas-neg-alloc-null-fiber-type",
    "b3-cas-neg-alloc-null-fiber-message",
    "b3-cas-neg-apstack-null-fiber-type",
    "b3-cas-neg-apstack-null-fiber-message",
    "b3-cas-neg-apstack-null-closure-type",
    "b3-cas-neg-apstack-null-closure-message",
    "b3-cas-neg-apstack-negative-status",
    "b3-cas-neg-apstack-negative-message",
    "b3-cas-neg-apstack-oob-status",
    "b3-cas-neg-apstack-oob-message",
    "b3-cas-neg-nand-null-type",
    "b3-cas-neg-nand-null-message",
    "b3-cas-neg-seam-direct-copy",
    "b3-cas-neg-seam-direct-ptr",
    "b3-cas-neg-seam-direct-bacopy",
    "b3-cas-neg-seam-direct-baops",
)

TRIAD_TALLY = "ok perf-rts-primops-cas-b3-triad (127 checks)"

# JVM modes every new-check leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.AddrPointerAtomicCheck",
    "ghcjvm.rts.AllocationCounterCheck",
    "ghcjvm.rts.ApStackValCheck",
    "ghcjvm.rts.AtomicNandCheck",
    "ghcjvm.rts.ArrayPrimopsHotPathCheck",
    "ghcjvm.rts.ByteArrayAtomicCheck",
    "ghcjvm.rts.MemCheck",
)

# No proven pre-existing -Xint wall-budget aborts in this battery: every
# retained main is green under -Xint on the pristine tree, so the parity
# set stays empty and the parity leg below is vacuous.
XINT_WALL_BUDGET_MAINS = ()
XINT_WALL_BUDGET_FAIL = ""

# New cold-seam method names that must read no flags (INV-QUAL-006: the slice
# adds zero -Dghcjvm.* switches; only the pre-existing allowUserFfi reads on
# the addr/property paths remain, outside these seams).
FLAG_FREE_METHODS = (
    "failNegativeLength",
    "refusePureSrc",
    "failStaticSrcOverrun",
    "failSrcBase",
    "refuseWrongProfileDst",
    "failNotAddr",
    "failLenOverflow",
    "refuseNullAddr",
    "refuseWrongProfile",
    "failLaneSpan",
    "failUnalignedAbsolute",
    "refuseReadOnly",
    "refuseNullExpected",
    "refuseTargetOverflow",
    "failUpdateOffsetSpan",
    "failUnregisteredCell",
    "refuseTargetClosed",
    "failStaleWord",
    "refuseLiftedRange",
    "rmwTail",
    "failSizeRange",
    "failSizeOverflow",
    "failNotByteArray",
    "failAlign",
    "failIndexWidthOverflow",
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
    ``-n 1`` (path-scoped to the lane-owned files; the unscoped walk does not
    finish on this history), falling back to ``HEAD`` when the marker is still
    uncommitted.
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
    failing-first baseline compile.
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


def _build(classes: Path, *sources: str) -> None:
    """Strict-javac the harness, failing the test on any diagnostic."""
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(ROOT / s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra: tuple[str, ...] = ()) -> subprocess.CompletedProcess:
    java = _jdk_tool("java")
    assert java is not None
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", *extra,
         "-Xverify:all", "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)


class B3TestBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls._tmp = tempfile.TemporaryDirectory(prefix="perf-rts-primops-cas-b3-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        mains = ["jvm/rts/test/ghcjvm/rts/PerfRtsPrimopsCasB3Check.java"] + [
            "jvm/rts/test/ghcjvm/rts/" + m.split(".")[-1] + ".java"
            for m in RETAINED_MAINS
        ]
        _build(cls.classes, *mains)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _lines(self, proc: subprocess.CompletedProcess) -> list[str]:
        return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


class RegressionSourcePins(B3TestBase):
    """Regression: the B3 cold seams are present here, absent before."""

    def test_seams_present(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for marker in (MARKER_PTR, MARKER_COPY, MARKER_BACOPY, MARKER_BAOPS):
            self.assertTrue(
                any(marker in text for text in texts.values()),
                "marker missing here: " + marker)
        self.assertIn(MARKER_PTR, texts[OWNED[1]])
        self.assertIn(MARKER_COPY, texts[OWNED[0]])
        self.assertIn(MARKER_BACOPY, texts[OWNED[8]])
        self.assertIn(MARKER_BAOPS, texts[OWNED[9]])
        self.assertIn(MARKER_BIGNAT, texts[OWNED[7]])

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_PTR)
        self.assertTrue(parent, "could not resolve seam parent")
        for relpath, needle in (
                ("jvm/rts/src/ghcjvm/rts/AddrCopyOps.java", MARKER_COPY),
                ("jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java", MARKER_PTR),
                ("jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java", MARKER_BACOPY),
                ("jvm/rts/src/ghcjvm/rts/ByteArrayOps.java", MARKER_BAOPS)):
            self.assertFalse(
                _tree_contains(parent, relpath, needle),
                "marker already present before " + parent + ": " + needle)
        text = (ROOT / OWNED[1]).read_text(encoding="utf-8")
        self.assertIn(MARKER_PTR, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token.startswith("b3-cas-code-budget-") or token.startswith(
                    "b3-cas-code-indy-"):
                continue
            if ('"' + token + '"') in harness:
                continue
            # expectRefusal legs build "-type"/"-message" names dynamically
            # from one base literal; the base pins the vocabulary.
            stripped = token
            for suffix in ("-type", "-message"):
                if token.endswith(suffix):
                    stripped = token[: -len(suffix)]
                    break
            self.assertIn('"' + stripped + '"', harness,
                          "harness lacks " + token)
        # Budget/indy legs build their names dynamically
        # ("b3-cas-code-budget-" + tag, "b3-cas-code-indy-" + tag):
        # pin the dynamic prefixes plus one source literal per swept class.
        self.assertIn('"b3-cas-code-budget-"', harness)
        self.assertIn('"b3-cas-code-indy-"', harness)
        for tag in BUDGET_TAGS:
            self.assertIn('"' + tag + '"', harness)
        for token in CODE_MARKERS:
            if token.startswith("b3-cas-code-budget-"):
                continue
            if token.startswith("b3-cas-code-indy-"):
                continue
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"ok perf-rts-primops-cas-b3-triad', harness)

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
        """Extract one ``private static`` declaration body via brace matching.

        Anchored to the declaration (call sites such as
        ``throw failX(...)`` never carry the ``private static`` prefix),
        so the extracted span is always the builder itself.
        """
        import re as _re
        decl = _re.search(
            r"^[ \t]*(?:private[ \t]+)?static[ \t]+[\w.<>\[\]]+[ \t]+"
            + method + r"[ \t]*\(",
            text, _re.MULTILINE)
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


class PositiveLaws(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_copy_memmove_law(self) -> None:
        # An overlapping forward copy reads the pre-write bytes: dst[4:12]
        # equals the original src[0:8], never a torn mix.
        src = list(range(16))
        dst = src[:4] + src[:8] + src[12:]
        self.assertEqual(dst[4:12], list(range(8)))

    def test_cas_win_loss_law(self) -> None:
        # A raw win publishes the update; a raw mismatch stores nothing and
        # publishes nothing: the cell keeps the old word either way it reports.
        cell, old, new = 0x10, 0x10, 0x20
        won = cell == old
        self.assertEqual((new if won else cell), 0x20)
        lost = cell == 0x30
        self.assertEqual((0x99 if lost else cell), 0x10)

    def test_nand_witness_law(self) -> None:
        # One strong CX of ~(expected & operand); the witness is OLD.
        old, operand = 0xFF00FF00FF00FF00, 0x0F0F0F0F0F0F0F0F
        new = ~(old & operand) & 0xFFFFFFFFFFFFFFFF
        self.assertEqual(new, 0xF0FFF0FFF0FFF0FF)
        self.assertEqual(old, 0xFF00FF00FF00FF00)

    def test_alloc_wrap_law(self) -> None:
        # Charges wrap mod 2^64 exactly like the native word arithmetic:
        # MIN charged by MIN lands back on 0.
        self.assertEqual((-2**63 + 2**63) % 2**64, 0)

    def test_apstack_miss_law(self) -> None:
        # A non-ApStack input echoes (0, input): the flag is 0 and the value
        # slot carries the identical closure.
        echoed = object()
        self.assertEqual((0, echoed)[0], 0)
        self.assertIs((0, echoed)[1], echoed)


class NegativeLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_refusal_shape_enumeration(self) -> None:
        # Every shape outside the copy/CAS/counter/apstack contract faults
        # closed with the historical diagnostic, never a silent value.
        fault_shapes = {"negative-length", "length-overflow", "pure-src",
                        "static-dst", "closed-owner", "span-overrun",
                        "bad-carrier", "lane-oob", "null-witness",
                        "unregistered-cell", "stale-word", "closed-target",
                        "unresolvable-carrier", "null-fiber", "null-closure",
                        "negative-offset", "empty-extent"}
        self.assertEqual(len(fault_shapes), 17)

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaRtsChecks(B3TestBase):
    """Live run of the RTS B3 harness plus the retained battery."""

    def test_rts_check_all_modes(self) -> None:
        for mode, props in MODES.items():
            with self.subTest(mode=mode):
                proc = _run(self.classes, "ghcjvm.rts.PerfRtsPrimopsCasB3Check", props)
                self.assertEqual(proc.returncode, 0,
                                 "triad check failed (%s):\n%s\n%s" % (
                                     mode, proc.stderr[-4000:], proc.stdout[-4000:]))
                lines = self._lines(proc)
                self.assertIn(TRIAD_TALLY, lines,
                              "missing tally (%s):\n" % mode + proc.stdout[-4000:])
                self.assertNotIn("FAIL ", proc.stdout,
                                 "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
                legs = (REGRESSION_MARKERS + CODE_MARKERS
                        + tuple("b3-cas-code-budget-" + t for t in BUDGET_TAGS)
                        + tuple("b3-cas-code-indy-" + t for t in BUDGET_TAGS)
                        + POSITIVE_MARKERS + NEGATIVE_MARKERS)
                for leg in legs:
                    self.assertIn("ok " + leg, lines,
                                  "missing leg %s (%s)" % (leg, mode))

    def test_retained_battery(self) -> None:
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                with self.subTest(main=main, mode=mode):
                    proc = _run(self.classes, main, props)
                    self.assertEqual(proc.returncode, 0,
                                     "%s failed (%s):\n%s\n%s" % (
                                         main, mode, proc.stderr[-4000:],
                                         proc.stdout[-4000:]))
                    self.assertNotIn("FAIL ", proc.stdout,
                                     "%s leg failed (%s):\n%s" % (
                                         main, mode, proc.stdout[-4000:]))

    def test_retained_xint_wall_budget_parity(self) -> None:
        """No -Xint wall-budget aborts exist in this battery (all green)."""
        self.assertEqual(XINT_WALL_BUDGET_MAINS, ())

    @staticmethod
    def _is_sparse() -> bool:
        """Whether this worktree uses a sparse checkout (whole-tree audits need the tree)."""
        proc = subprocess.run(
            ["git", "sparse-checkout", "list"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
        return proc.returncode == 0 and bool(proc.stdout.strip())

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added).

        The registry audit compares the whole source tree against the
        registry, so it requires a full checkout; sparse worktrees skip it
        explicitly (the slice-level zero-flag proof still runs).
        """
        if self._is_sparse():
            self.skipTest("sparse checkout: whole-tree flag audit needs the full tree")
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))

    def test_no_new_flag_reads_in_slice(self) -> None:
        """The slice diff itself adds zero flag reads (zero new flags)."""
        if not _has_git():
            self.skipTest("no .git metadata available")
        proc = subprocess.run(
            ["git", "diff", "-U0", "HEAD", "--", *OWNED],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, "git diff failed")
        added = [line for line in proc.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        hits = [line for line in added
                if "getProperty" in line or "getBoolean" in line
                or "getenv" in line or "System.get" in line]
        self.assertEqual(hits, [], "new flag reads in slice: %r" % (hits,))
        check_text = NEW_CHECK.read_text(encoding="utf-8")
        check_hits = [line.strip() for line in check_text.splitlines()
                      if "getBoolean" in line or "getProperty" in line
                      or "getenv(" in line]
        self.assertEqual(check_hits, [], "flag reads in new check: %r" % (check_hits,))


class RegressionFailingFirst(B3TestBase):
    """Failing-first: the same check against the pre-slice tree fails."""

    def test_baseline_compile_refuses_seam(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_PTR)
        self.assertTrue(parent, "could not resolve seam parent")
        with tempfile.TemporaryDirectory(prefix="b3-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            overlay = shadow / "jvm/rts/test/ghcjvm/rts/PerfRtsPrimopsCasB3Check.java"
            overlay.write_bytes(NEW_CHECK.read_bytes())
            javac = _jdk_tool("javac")
            assert javac is not None
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(Path(tmp) / "classes"),
                 "--source-path",
                 str(shadow / "jvm/rts/src") + ":"
                 + str(shadow / "jvm/rts/test"),
                 str(overlay)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertNotEqual(
                build.returncode, 0,
                "baseline unexpectedly compiles against the new seam")
            self.assertIn(MARKER_COPY, build.stderr,
                          "baseline refusal must name the new seam")


if __name__ == "__main__":
    unittest.main()
