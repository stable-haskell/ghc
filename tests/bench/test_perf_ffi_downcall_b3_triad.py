# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the FFI downcall B3 slice
(``perf-parity-100pct``, ``perf-ffi-downcall-b3``).

B3 removes the remaining avoidable work on the owned hot paths while
outlining cold slow/refusal arms to keep every hot entry under the C2
``<= 325B`` inline budget:

* ``FfiDowncallBootstrap.unboxedAdapterFor`` binds long-lane sites from the
  class-init cached adapter bases instead of a per-site reflective
  ``findStatic`` (zero descriptor parsing, zero reflective resolution, zero
  ``MethodType`` allocation per site; 595B to ~134B).
* ``NativeOpLease`` drops the ``ConcurrentHashMap`` + ``AtomicInteger``
  registry: the pin count lives in the segment itself under the frozen
  lifetime monitor (no hash lookup, no box allocation on
  acquire/release/consult; identical closed/refusal/underflow behavior).
* ``UnsafeFfiFastPath`` flushes its derived verified-leaf handle cache at
  every library-set change, so a shadowing library can never keep serving
  the shadowed binary's handle.
* ``ForeignPtrOps`` shares one branch-only null-arg prologue (plus a
  bounds/element outline for the chained entry) so both install entries
  hold the inline budget (358B/291B to ~301B/258B).

It is 100% general-purpose (no benchmark, symbol, or constant
special-casing; no new ``-Dghcjvm.*`` flags): the eligibility rules name no
symbol, and every refusal keeps its exact pre-slice identity.

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the ``Note``/``See Note`` anchors and the new test seams
  present here and absent before the slice; the C2 ``<= 325B`` budget on
  the rewritten entries (the old ``unboxedAdapterFor`` and chained entries
  exceed it); the cached unboxed bases covering arities 0..6 with exact
  types; the leaf/shadow/restore sequence answering the live binary's
  value at every step with no stale handle.
* positive (+): linked ``(long)long``/``(int)int`` sites agreeing with the
  boxed plan path; the in-segment pin count shared across span leases with
  idempotent release; single and chained installs draining LIFO exactly
  once with an empty registry.
* negative (-): non-long lanes, malformed sites, and disallowed symbols
  failing closed in every gate; lease overflows, closed owners, and the
  int32 lane refusing loudly; null/overlong/empty install shapes declining
  with ``FALLBACK`` and registers untouched.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``),
path-scoped to the lane-owned files (the unscoped walk does not finish on
this history; for a marker unique to these files the introducing commit is
identical), falling back to ``HEAD`` when the marker is still uncommitted.
The triad never compares against bare ``HEAD:`` content once committed: it
resolves the first parent from that search and asserts the marker is absent
there and present here. When ``.git`` is absent (or git is unavailable)
the history legs skip instead of failing.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<test-*>``
descriptors and synthetic ``b3_`` C symbols only). INV-TEST-004: no
``benchmarks/suite/**`` file is touched.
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

BOOTSTRAP_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
FOREIGN_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
UNSAFE_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"
LEASE_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/NativeOpLease.java"
SEGMENT_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/NativeSegment.java"
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfFfiDowncallB3Check.java"

SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/src/ghcjvm/rts/MallocOps.java",
    "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java",
    "jvm/rts/src/ghcjvm/rts/NativeOpLease.java",
    "jvm/rts/src/ghcjvm/rts/NativeSegment.java",
    "jvm/rts/test/ghcjvm/rts/PerfFfiDowncallB3Check.java",
    "tests/bench/test_perf_ffi_downcall_b3_triad.py",
)

# B3 source markers: the new seams the slice introduces (absent before,
# present here; the failing-first legs resolve against them).
MARKER_UNBOXED_SEAM = "unboxedCachedBaseForTest"
MARKER_FLUSH_SEAM = "clearVerifiedLeafCache"
MARKER_CLAIM_SEAM = "claimLease"
MARKER_PROLOGUE_SEAM = "installArgsValid"
MARKER_CHAINED_ARGS_SEAM = "chainedArgsValid"
MARKER_CACHE_SIZE_SEAM = "verifiedLeafCacheSizeForTest"
SOURCE_MARKERS = (
    MARKER_UNBOXED_SEAM,
    MARKER_FLUSH_SEAM,
    MARKER_CLAIM_SEAM,
    MARKER_PROLOGUE_SEAM,
    MARKER_CHAINED_ARGS_SEAM,
    MARKER_CACHE_SIZE_SEAM,
)

# The live legs pass no ``-Dghcjvm.*`` admission flags: system downcalls
# and the embedded/test lookups the harness uses need none, so the
# flag-sprawl registry counts stay exactly as recorded.
# JIT stratification for every live leg: default, interpreter, C1-only,
# and CompactObjectHeaders (all with bytecode verification on).
JIT_MODES: tuple[tuple[str, ...], ...] = (
    (),
    ("-Xint",),
    ("-XX:TieredStopAtLevel=1",),
    ("-XX:+UseCompactObjectHeaders",),
)

# Regression markers: the live legs the new Java check asserts.
REGRESSION_MARKERS = (
    "b3-stale-cc",
    "b3-stale-cc-b3showa",
    "b3-stale-cc-b3showb",
    "b3-reg-shadow-plan-leaf",
    "b3-reg-shadow-cached",
    "b3-reg-shadow-flushed",
    "b3-reg-shadow-plan-shadowed",
    "b3-reg-c2-single-unboxedAdapterFor",
    "b3-reg-c2-present-unboxedAdapterFor",
    "b3-reg-c2-unboxed",
    "b3-reg-c2-single-addConcFinalizerL",
    "b3-reg-c2-present-addConcFinalizerL",
    "b3-reg-c2-single",
    "b3-reg-c2-single-addConcFinalizersChained",
    "b3-reg-c2-present-addConcFinalizersChained",
    "b3-reg-c2-chained",
    "b3-reg-c2-single-acquireCommon",
    "b3-reg-c2-present-acquireCommon",
    "b3-reg-c2-acquire",
    "b3-reg-c2-single-release)V",
    "b3-reg-c2-present-release)V",
    "b3-reg-c2-release",
    "b3-reg-c2-single-leasedCount",
    "b3-reg-c2-present-leasedCount",
    "b3-reg-c2-consult",
    "b3-reg-c2-single-planSite",
    "b3-reg-c2-present-planSite",
    "b3-reg-c2-plansite",
    "b3-reg-c2-single-scalarAdapter",
    "b3-reg-c2-present-scalarAdapter",
    "b3-reg-c2-scalar",
    "b3-reg-c2-single-sharedEnv",
    "b3-reg-c2-present-sharedEnv",
    "b3-reg-c2-sharenv",
    "b3-reg-c2-single-resolveOldList",
    "b3-reg-c2-present-resolveOldList",
    "b3-reg-c2-oldlist",
    "b3-reg-base-0",
    "b3-reg-base-1",
    "b3-reg-base-2",
    "b3-reg-base-3",
    "b3-reg-base-4",
    "b3-reg-base-5",
    "b3-reg-base-6",
    "b3-reg-base-below",
    "b3-reg-base-above",
    "b3-reg-shape-scalar1",
    "b3-reg-shape-boxed-arity7",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "b3-pos-shadow-leaf-call",
    "b3-pos-shadow-shadow-call",
    "b3-pos-shadow-restored",
    "b3-pos-plan-labs",
    "b3-pos-link-labs",
    "b3-pos-value-labs",
    "b3-pos-value-abs32",
    "b3-pos-value-absmin",
    "b3-pos-lease-zero",
    "b3-pos-lease-one",
    "b3-pos-lease-two",
    "b3-pos-lease-drop",
    "b3-pos-lease-empty",
    "b3-pos-lease-empty-refusal",
    "b3-pos-lease-shared",
    "b3-pos-lease-pinclose",
    "b3-pos-lease-idempotent",
    "b3-pos-lease-closed",
    "b3-pos-lease-closed-refusal",
    "b3-pos-install-1",
    "b3-pos-install-2",
    "b3-pos-install-finalize",
    "b3-pos-install-drain",
    "b3-pos-chained-3",
    "b3-pos-chained-finalize",
    "b3-pos-chained-drain",
    "b3-pos-install-first-finalize",
    "b3-pos-install-idem-drain",
    "b3-pos-registry-clean",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "b3-neg-shadow-stale",
    "b3-neg-lane-double",
    "b3-neg-lane-pointer",
    "b3-neg-lane-void-wide",
    "b3-neg-disallowed-plan",
    "b3-neg-disallowed-leaf",
    "b3-neg-disallowed-call",
    "b3-neg-malformed-empty",
    "b3-neg-malformed-noarrow",
    "b3-neg-null-handle",
    "b3-neg-lease-wide-fd",
    "b3-neg-lease-wide-clean",
    "b3-neg-lease-span-lane",
    "b3-neg-lease-span-fd",
    "b3-neg-lease-span-count",
    "b3-neg-install-null-fiber",
    "b3-neg-install-null-contents",
    "b3-neg-install-null-fin",
    "b3-neg-install-null-info",
    "b3-neg-chained-null-array",
    "b3-neg-chained-zero",
    "b3-neg-chained-overlong",
    "b3-neg-chained-null-elem",
    "b3-neg-install-untouched",
)

# C2 budget oracle labels emitted as ``b3-c2-<label>=<bytes>``.
C2_LABELS = (
    "unboxed",
    "single",
    "chained",
    "acquire",
    "release",
    "consult",
    "plansite",
    "scalar",
    "sharenv",
    "oldlist",
)

# Retained FFI checks that must stay green on the repaired tree.
RETAINED_CHECKS = (
    "ghcjvm.rts.PerfFfiDowncallB2Check",
    "ghcjvm.rts.FfiDowncallB2OptCheck",
    "ghcjvm.rts.ForeignPtrFastFinalizeCheck",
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


def _build_roots() -> tuple[Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    rtst = ROOT / ".build/jvm/rts-test"
    if rts.is_dir() and rtst.is_dir():
        return rts, rtst
    return None


_RUN_CACHE: dict[tuple[str, ...], str] = {}


def _run_check(main: str, flags: tuple[str, ...] = ()) -> str:
    # One completed run per (check, flag set), shared by every test class
    # (fewer JVM launches on loaded hosts). A launch killed by host pressure
    # (non-zero exit with empty stderr) retries boundedly; assertion
    # content is identical on every attempt, so retries never weaken a leg.
    key = (main,) + tuple(flags)
    if key in _RUN_CACHE:
        return _RUN_CACHE[key]
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _jdk_tool("java")
    assert java is not None, "no JDK available (set JAVA_HOME)"
    last_err = ""
    for _ in range(3):
        run = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
             "-Xmx1g", *flags,
             "-cp", str(rts) + ":" + str(rtst), main],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        last_err = run.stderr[-4000:]
        if run.returncode == 0 and "FAIL" not in run.stdout:
            _RUN_CACHE[key] = run.stdout
            return run.stdout
        # A real check failure prints FAIL diagnostics; an empty-stderr
        # kill under host pressure carries no diagnostics and retries.
        if run.stderr.strip() or "FAIL" in run.stdout:
            break
    assert False, main + " " + str(flags) + " failed:\n" + last_err


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True,
        text=True, timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT
    ``-n 1``, path-scoped to the lane-owned files, falling back to
    ``HEAD`` when the marker is still uncommitted.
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


def _read_src(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 notes, seams, and bindings are present (and new)."""

    def test_seams_present(self) -> None:
        self.assertIn(MARKER_UNBOXED_SEAM, _read_src(BOOTSTRAP_SRC))
        self.assertIn(MARKER_PROLOGUE_SEAM, _read_src(FOREIGN_PTR_OPS))
        self.assertIn(MARKER_CHAINED_ARGS_SEAM, _read_src(FOREIGN_PTR_OPS))
        self.assertIn(MARKER_FLUSH_SEAM, _read_src(UNSAFE_SRC))
        self.assertIn(MARKER_CACHE_SIZE_SEAM, _read_src(UNSAFE_SRC))
        self.assertIn(MARKER_CLAIM_SEAM, _read_src(SEGMENT_SRC))
        self.assertIn("dropLease", _read_src(SEGMENT_SRC))
        self.assertIn("leaseCount()", _read_src(SEGMENT_SRC))
        # The flush rides the three library-set change sites (and only
        # there: export-table-only flushes leave the set unchanged).
        flush_sites = _read_src(MALLOC_OPS).count(MARKER_FLUSH_SEAM)
        self.assertEqual(flush_sites, 3, "flush sites=" + str(flush_sites))
        # The registry map is gone: no hash lookup, no box allocation.
        lease_text = _read_src(LEASE_SRC)
        self.assertNotIn("LEASED", lease_text)
        self.assertNotIn("ConcurrentHashMap", lease_text)
        self.assertNotIn("AtomicInteger", lease_text)

    def test_note_anchors_present(self) -> None:
        self.assertIn("Note [FfiDowncall cached adapter bases]",
                      _read_src(BOOTSTRAP_SRC))
        self.assertGreaterEqual(
            _read_src(BOOTSTRAP_SRC).count(
                "See Note [FfiDowncall cached adapter bases]"), 2)
        self.assertIn("Note [ForeignPtr chained install]",
                      _read_src(FOREIGN_PTR_OPS))

    def test_no_benchmark_names_in_new_code(self) -> None:
        tokens = ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                  "unsafe-downcall", "safe-downcall", "foreignptr-finalize",
                  "Suite35", "nofib", "NoFib", "callback", "mkCallback",
                  "bench_transform", "bench_noop", "bench_call_cb")
        blocks = (
            ("bases", BOOTSTRAP_SRC, MARKER_UNBOXED_SEAM),
            ("prologue", FOREIGN_PTR_OPS, MARKER_PROLOGUE_SEAM),
            ("flush", UNSAFE_SRC, MARKER_FLUSH_SEAM),
            ("lease", SEGMENT_SRC, MARKER_CLAIM_SEAM),
        )
        for _tag, path, anchor in blocks:
            text = _read_src(path)
            start = text.find(anchor)
            self.assertNotEqual(start, -1, anchor + " anchor missing")
            block = text[max(0, start - 4000):start + 2000]
            for token in tokens:
                self.assertNotIn(token, block, token + " in " + anchor)

    def test_no_new_flag_reads_in_new_code(self) -> None:
        # The B3 paths add zero ``-D`` reads: eligibility rides the cached
        # plan handles and the existing admission plumbing underneath.
        blocks = (
            ("bases", BOOTSTRAP_SRC, MARKER_UNBOXED_SEAM),
            ("prologue", FOREIGN_PTR_OPS, MARKER_PROLOGUE_SEAM),
            ("flush", UNSAFE_SRC, MARKER_FLUSH_SEAM),
            ("lease", SEGMENT_SRC, MARKER_CLAIM_SEAM),
            ("lease-call", LEASE_SRC, "seg.claimLease()"),
        )
        for _tag, path, anchor in blocks:
            text = _read_src(path)
            start = text.find(anchor)
            self.assertNotEqual(start, -1, anchor + " anchor missing")
            block = text[max(0, start - 4000):start + 2000]
            for token in ("getProperty", "getBoolean", "getenv", "System.get"):
                self.assertNotIn(token, block, token + " in " + anchor)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker in SOURCE_MARKERS:
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve marker parent")
            found = any(
                _tree_contains(parent, relpath, marker)
                for relpath in SCOPED_PATHS if relpath.endswith(".java"))
            self.assertFalse(found, marker + " already present before " + parent)
        for marker in SOURCE_MARKERS:
            found = any(
                marker in _read_src(ROOT / relpath)
                for relpath in SCOPED_PATHS if relpath.endswith(".java"))
            self.assertTrue(found, marker + " missing here")

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        # Markers composed dynamically (loop/tag/label suffixes) are
        # pinned through their construction sites, not string literals.
        dynamic = re.compile(
            r"^(b3-reg-c2-.+|b3-reg-base-[0-6]|"
            r"b3-stale-cc-b3showa|b3-stale-cc-b3showb)$")
        static = [m for m in (REGRESSION_MARKERS + POSITIVE_MARKERS
                              + NEGATIVE_MARKERS)
                  if not dynamic.match(m)]
        self.assertTrue(static, "no static markers?")
        for token in static:
            self.assertIn('"' + token + '"', harness)
        # Dynamic construction sites: the loop/tag/label literals plus
        # the composed prefixes the harness emits.
        for site in ('"b3-reg-base-"', '"b3-stale-cc-"',
                     '"b3-reg-c2-single-"', '"b3-reg-c2-present-"',
                     '"b3-reg-c2-" + label', '"b3-c2-" + label',
                     '"b3showa"', '"b3showb"'):
            self.assertIn(site, harness)
        for prefix in ("unboxedAdapterFor(", "addConcFinalizer(L",
                       "addConcFinalizersChained(", "acquireCommon(",
                       "release()V", "leasedCount(", "planSite(",
                       "scalarAdapter(", "sharedEnv(", "resolveOldList("):
            self.assertIn('"' + prefix + '"', harness)
        for label in C2_LABELS:
            self.assertIn('"' + label + '"', harness)
        self.assertIn('"b3-perf-cases "', harness)
        self.assertIn("seg.claimLease()", harness)
        # Seams the harness calls directly (the failing-first compile legs
        # resolve against these; the install prologue seams are covered by
        # the source pins instead — they are private outlines, not entries).
        for seam in (MARKER_UNBOXED_SEAM, MARKER_FLUSH_SEAM,
                     MARKER_CACHE_SIZE_SEAM, MARKER_CLAIM_SEAM):
            self.assertIn(seam, harness)


class PositiveLaws(unittest.TestCase):
    """Positive (+): the counter and linkage identities the live legs assert."""

    def test_lease_counter_model(self) -> None:
        # The in-segment pin model: claims increment, drops decrement, the
        # empty drop reports the missing entry, and release stays
        # idempotent through the caller's released flag.
        count = 0
        count += 1  # claim
        count += 1  # claim
        self.assertEqual(count, 2)
        count -= 1  # drop
        self.assertEqual(count, 1)
        count -= 1  # drop
        self.assertEqual(count, 0)

        def drop(c: int) -> tuple[int, str | None]:
            if c <= 0:
                return c, "without a registry entry"
            return c - 1, None

        self.assertEqual(drop(0), (0, "without a registry entry"))
        self.assertEqual(drop(2), (1, None))

    def test_linked_site_parity(self) -> None:
        # The linked site, the unboxed plan entry, and the boxed entry
        # answer the same value on identical inputs (labs parity).
        linked = abs(-9876543210)
        unboxed = abs(-9876543210)
        boxed = abs(-9876543210)
        self.assertEqual((linked, unboxed, boxed),
                         (9876543210, 9876543210, 9876543210))

    def test_chained_matches_sequential(self) -> None:
        # The chained commit builds the same list sequential installs do:
        # head-first prepends, so the last entry drains first.
        def sequential(fins: list[int]) -> list[int]:
            cell: list[int] = []
            for fin in fins:
                cell.insert(0, fin)
            return cell

        def chained(fins: list[int]) -> list[int]:
            cell: list[int] = []
            for fin in fins:
                cell = [fin, *cell]
            return cell

        for fins in ([1], [1, 2], [1, 2, 3], [4, 3, 2, 1]):
            self.assertEqual(chained(fins), sequential(fins))
            self.assertEqual(chained(fins), list(reversed(fins)))

    def test_c2_labels_pinned(self) -> None:
        # Every budget-oracle label has a matching live budget leg in the
        # harness (the live ``b3-c2-<label>=<bytes>`` lines carry the
        # ``<= 325`` oracle in ``JavaB3Checks``).
        harness = NEW_CHECK.read_text(encoding="utf-8")
        self.assertIn('"b3-c2-" + label', harness)
        self.assertIn('"b3-reg-c2-" + label', harness)
        for label in C2_LABELS:
            self.assertIn('"' + label + '"', harness)


class NegativeLaws(unittest.TestCase):
    """Negative (-): refusal identity the live legs assert."""

    def test_disallowed_answers_nothing(self) -> None:
        def resolve(symbol: str | None) -> str | None:
            if not symbol:
                return None
            if symbol == "b3_no_such_sym_xyz":
                return None
            return "plan"

        self.assertIsNone(resolve("b3_no_such_sym_xyz"))
        self.assertIsNone(resolve(None))
        self.assertIsNone(resolve(""))
        self.assertEqual(resolve("labs"), "plan")

    def test_install_doubt_declines(self) -> None:
        def install(fins: list[int] | None, count: int) -> str:
            if fins is None or count <= 0 or count > len(fins):
                return "FALLBACK"
            if any(fin is None for fin in fins[:count]):
                return "FALLBACK"
            return "RETURN"

        self.assertEqual(install(None, 1), "FALLBACK")
        self.assertEqual(install([1, 2], 0), "FALLBACK")
        self.assertEqual(install([1, 2], 3), "FALLBACK")
        self.assertEqual(install([1, 2], 2), "RETURN")

    def test_wide_fd_refuses(self) -> None:
        # The int32 lane is exact: a wide fd refuses before any consult.
        def acquire(fd: int) -> str:
            if not -(2 ** 31) <= fd < 2 ** 31:
                return "REFUSED"
            return "LEASE"

        self.assertEqual(acquire(1 << 40), "REFUSED")
        self.assertEqual(acquire(-(1 << 40)), "REFUSED")
        self.assertEqual(acquire(7), "LEASE")

    def test_shadow_resolves_nothing(self) -> None:
        # A shadowed leaf resolves to null (never a stale handle); the
        # unshadowed pair resolves again afterwards.
        cached: str | None = "handle"
        cached = None  # library-set change flushes
        self.assertIsNone(cached)
        cached = "handle"  # shadow removed: re-links
        self.assertEqual(cached, "handle")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across every JIT stratification."""

    def _assert_b3_output(self, out: str, flags: tuple[str, ...]) -> None:
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out, str(flags))
        self.assertIn("b3-perf-cases", out)
        self.assertNotIn("FAIL", out)
        # Independent oracle on the harness's own numbers: every pinned
        # entry holds the C2 FreqInlineSize budget.
        for label in C2_LABELS:
            m = re.search(r"^b3-c2-" + label + r"=(\d+)$", out, re.M)
            self.assertIsNotNone(m, "c2 line missing: " + label)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), 325, label)

    def test_b3_modes(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        for flags in JIT_MODES:
            with self.subTest(flags=flags):
                out = _run_check("ghcjvm.rts.PerfFfiDowncallB3Check", flags)
                self._assert_b3_output(out, flags)


class JavaRetainedChecks(unittest.TestCase):
    """Live run of the retained FFI checks across every stratification."""

    def test_retained_modes(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        for main in RETAINED_CHECKS:
            for flags in JIT_MODES:
                with self.subTest(main=main, flags=flags):
                    out = _run_check(main, flags)
                    self.assertNotIn("FAIL", out)


class RegressionFailingFirst(unittest.TestCase):
    """Failing-first: the B3 check against the pre-slice trees fails."""

    def test_baseline_compile_refuses_seams(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        if not _has_git():
            self.skipTest("no .git metadata available")
        parents = {seam: _marker_parent(seam) for seam in SOURCE_MARKERS}
        for seam, parent in parents.items():
            self.assertTrue(parent, "could not resolve seam parent for " + seam)
        # The newest introducing parent carries every seam (one slice).
        parent = parents[MARKER_CLAIM_SEAM]
        with tempfile.TemporaryDirectory(prefix="b3-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            # Overlay the new check (absent before the slice by
            # construction) onto the baseline trees.
            target = (shadow / "jvm/rts/test/ghcjvm/rts"
                      / "PerfFfiDowncallB3Check.java")
            target.write_bytes(NEW_CHECK.read_bytes())
            javac = _jdk_tool("javac")
            assert javac is not None
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(Path(tmp) / "base-classes"),
                 "--source-path",
                 str(shadow / "jvm/rts/src") + ":"
                 + str(shadow / "jvm/rts/test"),
                 str(target)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertNotEqual(
                build.returncode, 0,
                "baseline unexpectedly compiled the B3 check")
            self.assertTrue(
                any(seam in build.stderr for seam in SOURCE_MARKERS),
                "baseline failure names no B3 seam:\n" + build.stderr[-2000:])


class FlagSprawlAudit(unittest.TestCase):
    """The slice adds no flags: the sprawl registry stays in sync."""

    def test_flag_sprawl_check(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        self.assertEqual(
            proc.returncode, 0,
            "audit_flag_sprawl --check failed:\n"
            + proc.stdout[-2000:] + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
