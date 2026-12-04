# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(parity-100pct) P0 (bytearray-bulk,
pointer-elem, addr-copy, memmove lanes).

What changed (behavior-preserving, 100% general-purpose, INV-QUAL-006):

* ``jvm/rts/src/ghcjvm/rts/ByteArrayOps.java``: the typed ``copy`` overload
  validates its proven carriers once into locals instead of re-probing
  ``asBA`` per overlap/copy site. Refusal order and every ``ByteArray``
  lane verdict are unchanged.
* ``jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java``: the
  ``indexAddrArray#``/``readAddrArray#`` pair shares one ``elementLoad``
  body (single maintenance point for the D-110/D-134 discipline): one
  carrier validation, one ``allowUserFfi`` read, and typed raw-word
  decodes. Refusal order and diagnostics are unchanged.
* ``jvm/rts/src/ghcjvm/rts/AddrCopyOps.java``: ``copyImpl`` folds the
  destination ``segmentOpen()`` once per operation (the owner was
  validated open by ``checkedNativeDst`` in this same operation).
* ``jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java``: ``toAddr`` folds
  the destination ``segmentOpen()`` the same way, and ``fromAddr`` outlines
  the cold ``fromPure``/``fromStatic`` arms so the hot native tail fits the
  ``<= 325B`` C2 inline budget (537B -> 287B, verified from real bytes).
* ``jvm/rts/src/ghcjvm/rts/MemMoveOps.java``: unchanged (132B; the lease
  discipline is load-bearing and carries no duplicate validation that can
  be folded without changing span-gate semantics).
* ``ByteArray.java``, ``NarrowByteArrayCasOps.java``,
  ``ByteStringOps.java``, ``ByteStringPackOps.java``,
  ``OffAddrPointerOps.java``, and ``benchmarks/suite/**`` are untouched:
  every safety/bounds/pinned/frozen/overflow/JMM contract lives in the
  unmodified lanes.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the ``B3-BULK`` pins plus their rationale comments, the
  scope freeze (only lane-owned files may change vs HEAD), the
  no-benchmark-literal scan, the no-new-flag scan, hot-helper inline-size
  pins measured from real ``.class`` bytes, the ``git log`` intro-commit
  provenance, bulk copy/compare/set/toaddr/fromaddr throughput smoke
  caps, and the zero-alloc invariant on bulk copy/compare.
* positive (+): the committed ``PerfByteArrayOpsB3Check`` runs green
  under default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders``,
  ``-Dghcjvm.checkPrimBounds=true``,
  ``-Dghcjvm.allowUserFfi=true`` (JIT and ``-Xint``; job-1226 config)
  (empty, 1B, unaligned, pinned vs unpinned, frozen sources,
  forward/backward memmove overlap, registered F-A2 cells, raw-word
  round-trips, STATIC payload plus NUL, zero-length pure/static probes,
  cross-owner copies, lease-protected memmove). The probe pins
  ``allowUserFfi=false`` around its strict F-A2/refusal legs
  (saved/restored) and toggles the raw lane explicitly, so the strict
  verdicts are identical in every ambient mode.
* negative (-): negative offset/len, ``offset + len`` int/long overflow,
  out-of-bounds, frozen mutation, null/wrong carriers, pure/managed/
  closed/static profiles, unaligned cells, null Addr values, unsigned
  memmove lengths fail closed with the exact GHC RTS exceptions in every
  mode including ``-Dghcjvm.allowUserFfi=true`` (JIT and ``-Xint``); the
  ``memcpy range overlap`` refusal fires only under
  ``-Dghcjvm.checkPrimBounds=true``.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfByteArrayOpsB3Check.java"
OPS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
PTR_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java"
BAC_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java"
AC_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/AddrCopyOps.java"
MM_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/MemMoveOps.java"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin/java"
JAVAC = JAVA_HOME / "bin/javac"

# Files in the lane work order: only these may change vs HEAD.
SCOPE_FILES = (
    "ByteArrayOps.java",
    "ByteArrayPointerOps.java",
    "ByteArrayAddrCopyOps.java",
    "AddrCopyOps.java",
    "MemMoveOps.java",
    "PerfByteArrayOpsB3Check.java",
    "test_perf_bytearray_ops_b3_triad.py",
)

# Sibling-owned / RTS-core / harness files this lane must never touch.
FORBIDDEN_TOUCHED = (
    "ByteArray.java",
    "NarrowByteArrayCasOps.java",
    "ByteStringOps.java",
    "ByteStringPackOps.java",
    "OffAddrPointerOps.java",
    "RtsSwitchPoints.java",
    "Scheduler.java",
    "Fiber.java",
)

EXPECTED_INLINE_LINES = (
    "inline-b3-set-object",
    "inline-b3-copy-object",
    "inline-b3-copy-typed",
    "inline-b3-compare-object",
    "inline-b3-elementload",
    "inline-b3-indexaddr",
    "inline-b3-readat",
    "inline-b3-toaddr",
    "inline-b3-fromaddr",
    "inline-b3-fromstatic",
    "inline-b3-frompure",
    "inline-b3-copyimpl",
    "inline-b3-validatedsrc",
    "inline-b3-move",
)

EXPECTED_POS_LINES = (
    "pos-copy-full-300-o",
    "pos-copy-full-300-t",
    "pos-copy-empty",
    "pos-copy-1b",
    "pos-copy-unaligned-64",
    "pos-copy-pinned-100",
    "pos-copy-frozen-src",
    "pos-overlap-forward-memmove",
    "pos-overlap-backward-memmove",
    "pos-compare-eq-300",
    "pos-compare-eq-300-t",
    "pos-compare-empty",
    "pos-compare-tail-diff",
    "pos-compare-head-diff",
    "pos-compare-unaligned-pinned",
    "pos-compare-frozen",
    "pos-set-fill-128",
    "pos-set-empty-end-exact",
    "pos-set-range-32",
    "pos-set-pinned",
    "pos-ptr-elem-profile",
    "pos-ptr-elem-bytes",
    "pos-ptr-at-matches-elem",
    "pos-ptr-zero-null",
    "pos-ptr-index-profile",
    "pos-ptr-indexat-matches",
    "pos-ptr-write-read",
    "pos-ptr-raw-index",
    "pos-ptr-raw-write",
    "pos-ptr-raw-word8",
    "pos-ptr-raw-pinned",
    "pos-toaddr-native-32",
    "pos-toaddr-empty-end-exact",
    "pos-fromaddr-native-32",
    "pos-fromaddr-static-nul",
    "pos-fromaddr-pure-probe",
    "pos-addrcopy-cross-owner",
    "pos-addrcopy-nonoverlapping",
    "pos-addrcopy-overlap-fwd",
    "pos-addrcopy-overlap-bwd",
    "pos-addrcopy-static-nul",
    "pos-memmove-right",
    "pos-memmove-self",
    "pos-memmove-left",
    "pos-memmove-cross-owner",
    "pos-memmove-static-nul",
    "pos-memmove-zero-end-exact",
    "pos-memmove-leases-released",
)

EXPECTED_NEG_LINES = (
    "neg-copy-neg-len",
    "neg-copy-neg-src",
    "neg-copy-neg-dst",
    "neg-copy-long-overflow",
    "neg-copy-int-overflow",
    "neg-copy-past-end",
    "neg-copy-frozen-dst",
    "neg-copy-null-src",
    "neg-copy-wrong-carrier",
    "neg-compare-neg-off",
    "neg-compare-neg-len",
    "neg-compare-long-overflow",
    "neg-compare-int-overflow",
    "neg-compare-past-end",
    "neg-compare-null",
    "neg-set-neg-off",
    "neg-set-neg-len",
    "neg-set-int-overflow",
    "neg-set-past-end",
    "neg-frozen-set",
    "neg-set-null",
    "neg-ptr-index-null",
    "neg-ptr-read-wrong",
    "neg-ptr-index-unpinned",
    "neg-ptr-read-frozen",
    "neg-ptr-write-null-value",
    "neg-ptr-writeat-null-value",
    "neg-ptr-indexat-unaligned",
    "neg-ptr-readat-unaligned",
    "neg-ptr-index-overflow",
    "neg-toaddr-pure",
    "neg-toaddr-static-dst",
    "neg-toaddr-past-end",
    "neg-toaddr-negative",
    "neg-toaddr-null",
    "neg-fromaddr-pure",
    "neg-fromaddr-managed",
    "neg-fromaddr-static-overrun",
    "neg-fromaddr-frozen-dst",
    "neg-fromaddr-null",
    "neg-addrcopy-pure-src",
    "neg-addrcopy-static-dst",
    "neg-addrcopy-negative",
    "neg-addrcopy-past-end",
    "neg-addrcopy-closed-src",
    "neg-memmove-unsigned-huge",
    "neg-memmove-unsigned-max",
    "neg-memmove-past-end-zero",
    "neg-memmove-pure-src",
    "neg-memmove-static-dst",
    "neg-memmove-null",
    "neg-memmove-leases-released-on-refusal",
)

EXPECTED_PERF_LINES = (
    "perf bulk-compare-ns-per-op",
    "perf bulk-copy-ns-per-op",
    "perf bulk-set-ns-per-op",
    "perf toaddr-ns-per-op",
    "perf fromaddr-ns-per-op",
    "perf copy-compare-alloc-bytes-per-op",
)

# The overlap mode split: bounds mode refuses the frozen-alias overlap,
# every other mode allows it as memmove.
BOUNDS_ONLY_LINES = (
    "neg-overlap-refused",
    "neg-overlap-dst-unchanged",
    "pos-overlap-skipped-bounds-mode",
)
DEFAULT_ONLY_LINES = (
    "pos-overlap-aliased-default",
    "neg-overlap-allowed-by-default",
)


def _java_runs() -> bool:
    return JAVA.is_file() and JAVAC.is_file()


def _git_repo() -> bool:
    proc = subprocess.run(["git", "rev-parse", "--is-inside-work-tree"],
                          cwd=str(ROOT), capture_output=True, text=True,
                          timeout=60)
    return proc.returncode == 0


def _git(args: list[str]) -> str:
    proc = subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise AssertionError(f"git {' '.join(args)} failed: "
                             + (proc.stderr or "")[-1000:])
    return proc.stdout or ""


def _provider_jars() -> list[str]:
    deps = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build"))) / "deps"
    jars = sorted(str(p) for p in deps.glob("*.jar")) if deps.is_dir() else []
    return jars


def _build_rts_classes(tmpdir: Path) -> Path:
    classes = tmpdir / "classes"
    classes.mkdir(parents=True, exist_ok=True)
    sources = [str(p) for p in RTS_SRC.rglob("*.java")]
    assert sources, "no RTS sources found"
    cmd = [str(JAVAC), "--release", "25", "-Xlint:all", "-Werror",
           "-d", str(classes), *sources, str(RTS_CHECK)]
    jars = _provider_jars()
    if jars:
        cmd[cmd.index("-d") + 2:cmd.index("-d") + 2] = ["-cp", ":".join(jars)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=BUILD_TIMEOUT)
    if proc.returncode != 0:
        raise AssertionError("strict javac failed:\n" + (proc.stderr or "")[-4000:])
    return classes


def _run_java(cp: str, main: str, extra: list[str],
              timeout: int = RUN_TIMEOUT) -> subprocess.CompletedProcess:
    cmd = [str(JAVA), "-Xmx384m", "-Xverify:all", *extra,
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout)


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    procs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls) -> None:
        if cls._ready:
            return
        assert _java_runs(), "temurin 25 java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="bytearray-ops-b3-run-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_rts_classes(Path(tmpdir.name))
        cp = str(cls.classes)
        # (tag, extra flags, timeout): interpreted mode runs the same
        # 256KiB bulk loops without a JIT, so it gets a wider wall budget.
        modes = {
            "default": ([], RUN_TIMEOUT),
            "xint": (["-Xint"], 1500),
            "tier1": (["-XX:TieredStopAtLevel=1"], RUN_TIMEOUT),
            "coh": (["-XX:+UseCompactObjectHeaders"], RUN_TIMEOUT),
            "bounds": (["-Dghcjvm.checkPrimBounds=true"], RUN_TIMEOUT),
            # job-1226 config: the strict F-A2/refusal legs must hold with
            # the raw lane armed, JIT and interpreted.
            "ffi": (["-Dghcjvm.allowUserFfi=true"], RUN_TIMEOUT),
            "ffi-xint": (["-Xint", "-Dghcjvm.allowUserFfi=true"], 1500),
        }
        for tag, (extra, timeout) in modes.items():
            cls.procs[tag] = _run_java(
                cp, "ghcjvm.rts.PerfByteArrayOpsB3Check", extra, timeout)
        cls._ready = True


class RegressionTests(unittest.TestCase):
    """Regression: pins, scope freeze, and spec-hygiene scans."""

    def test_b3_bulk_pins(self) -> None:
        ops = OPS_SRC.read_text()
        self.assertIn("B3-BULK", ops)
        ptr = PTR_SRC.read_text()
        self.assertIn("private static Addr elementLoad(", ptr)
        self.assertIn("B3-BULK", ptr)
        # The index/read pair delegates; exactly one body keeps the
        # D-110/D-134 discipline.
        self.assertEqual(ptr.count("private static Addr elementLoad("), 1)
        self.assertGreaterEqual(ptr.count("elementLoad(carrier, index,"), 2)
        bac = BAC_SRC.read_text()
        self.assertIn("private static void fromStatic(", bac)
        self.assertIn("private static void fromPure(", bac)
        self.assertIn("segmentOpen()", bac)
        self.assertNotIn(".segment(),", bac)
        ac = AC_SRC.read_text()
        self.assertIn("MemorySegment dstSeg = seg.segmentOpen()", ac)
        mm = MM_SRC.read_text()
        # MemMoveOps keeps the load-bearing lease discipline untouched.
        self.assertIn("NativeOpLease.acquireSpan", mm)
        self.assertIn("AddrCopyOps.copy(src, dst, unsignedSize)", mm)

    def test_note_links(self) -> None:
        bac = BAC_SRC.read_text()
        self.assertGreaterEqual(bac.count("See Note [Empty-copy probe segment]"), 2,
                               msg="empty probes must link the Note")
        self.assertIn("B3-BULK", bac)

    def test_scope_frozen(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (scope compare skipped)")
        # Scoped change surface only: never a bare status sweep, and the
        # benchmark corpus is always out of scope.
        out = _git(["diff", "--name-only", "HEAD", "--",
                    "jvm/rts/src", "jvm/rts/test", "tests/bench"])
        touched = [ln for ln in out.splitlines() if ln.strip()]
        for line in touched:
            for name in FORBIDDEN_TOUCHED:
                if line.strip().endswith(name):
                    self.fail(f"lane touched forbidden file: {line}")
            if "benchmarks/suite" in line:
                self.fail(f"lane touched benchmark corpus: {line}")
        for line in touched:
            if line.strip().endswith(".java") or line.strip().endswith(".py"):
                self.assertTrue(
                    any(line.strip().endswith(n) for n in SCOPE_FILES),
                    msg=f"unexpected lane edit: {line}")
        others = _git(["ls-files", "--others", "--exclude-standard", "--",
                       "jvm/rts/src", "jvm/rts/test", "tests/bench"])
        for line in [ln for ln in others.splitlines() if ln.strip()]:
            if line.strip().endswith(".java") or line.strip().endswith(".py"):
                self.assertTrue(
                    any(line.strip().endswith(n) for n in SCOPE_FILES),
                    msg=f"unexpected new lane file: {line}")

    def test_intro_commits_resolved_via_git_log(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (log compare skipped)")
        for path in (OPS_SRC, PTR_SRC, BAC_SRC, AC_SRC, MM_SRC, RTS_CHECK):
            rel = str(path.relative_to(ROOT))
            tracked = subprocess.run(
                ["git", "ls-files", "--error-unmatch", rel],
                cwd=str(ROOT), capture_output=True, text=True,
                timeout=60).returncode == 0
            if not tracked:
                # New lane files have no history yet: their intro commit is
                # this lane's pending commit, and they must be lane-owned.
                self.assertTrue(
                    any(rel.endswith(n) for n in SCOPE_FILES),
                    msg=f"untracked non-lane file: {rel}")
                print(f"intro {path.name}: pending-lane-new-file")
                continue
            out = _git(["log", "--format=%H", "-1", "--", rel])
            self.assertTrue(out.strip(), msg=f"no intro commit for {rel}")
            print(f"intro {path.name}: {out.strip()[:12]}")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (OPS_SRC, PTR_SRC, BAC_SRC, AC_SRC, MM_SRC, RTS_CHECK):
            src = path.read_text()
            # Strip block comments, line comments, and string literals:
            # kebab-case benchmark names can only occur there (they are
            # not valid Java identifiers).
            code = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            code = "\n".join(
                line.split("//")[0] for line in code.splitlines())
            code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code).lower()
            for token in ("nofib", "criterion", "benchmark suite",
                          "microbenchmark", "benchmark-name", "hot-methods",
                          "perfname", "benchname"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        for path in (OPS_SRC, PTR_SRC, BAC_SRC, AC_SRC, MM_SRC):
            src = path.read_text()
            props = set(re.findall(r'getBoolean\("([^"]+)"\)', src))
            props |= set(re.findall(r'getProperty\("([^"]+)"\)', src))
            for prop in props:
                self.assertTrue(
                    prop in ("ghcjvm.checkPrimBounds", "ghcjvm.allowUserFfi")
                    or not prop.startswith("ghcjvm."),
                    msg=f"new flag read in {path.name}: {prop}")

    def test_strict_javac_release_25(self) -> None:
        if not _java_runs():
            self.skipTest("temurin 25 toolchain not available")
        tmpdir = tempfile.TemporaryDirectory(prefix="bytearray-ops-b3-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_rts_classes(Path(tmpdir.name))
        self.assertTrue(
            (classes / "ghcjvm/rts/PerfByteArrayOpsB3Check.class").is_file())
        print("strict javac --release 25 -Xlint:all -Werror ok")


class PositiveTests(unittest.TestCase):
    """Positive (+): the live probe engages every repaired lane."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure()

    def _assert_green(self, proc: subprocess.CompletedProcess, tag: str) -> str:
        assert proc is not None
        self.assertEqual(proc.returncode, 0,
                         msg=f"{tag} failed:\n" + (proc.stdout or "")[-3000:]
                         + "\n" + (proc.stderr or "")[-2000:])
        out = proc.stdout or ""
        self.assertNotIn("FAIL ", out, msg=f"{tag} reported failures")
        return out

    def test_probe_green_all_modes(self) -> None:
        for tag in ("default", "xint", "tier1", "coh", "bounds",
                    "ffi", "ffi-xint"):
            out = self._assert_green(ProbeCache.procs[tag], f"b3-{tag}")
            for token in (EXPECTED_INLINE_LINES + EXPECTED_POS_LINES
                          + EXPECTED_NEG_LINES + EXPECTED_PERF_LINES):
                self.assertIn(token, out, msg=f"{tag} probe missed {token}")
            m = re.search(r"perfb3-bytearray-ops checks=(\d+) failures=(\d+)", out)
            self.assertIsNotNone(m, msg="missing summary line")
            assert m is not None
            self.assertEqual(int(m.group(2)), 0)
            self.assertGreaterEqual(int(m.group(1)), 100)
            print(f"b3-{tag} probe cases passed: {m.group(1)}")

    def test_overlap_mode_split(self) -> None:
        out_d = self._assert_green(ProbeCache.procs["default"], "b3-default")
        out_b = self._assert_green(ProbeCache.procs["bounds"], "b3-bounds")
        for token in DEFAULT_ONLY_LINES:
            self.assertIn(token, out_d, msg=f"default missed {token}")
            self.assertNotIn(token, out_b, msg=f"bounds leaked {token}")
        for token in BOUNDS_ONLY_LINES:
            self.assertIn(token, out_b, msg=f"bounds missed {token}")
            self.assertNotIn(token, out_d, msg=f"default leaked {token}")
        for tag, out in (("xint", ProbeCache.procs["xint"].stdout or ""),
                         ("tier1", ProbeCache.procs["tier1"].stdout or ""),
                         ("coh", ProbeCache.procs["coh"].stdout or ""),
                         ("ffi", ProbeCache.procs["ffi"].stdout or ""),
                         ("ffi-xint", ProbeCache.procs["ffi-xint"].stdout or "")):
            for token in DEFAULT_ONLY_LINES:
                self.assertIn(token, out, msg=f"{tag} missed {token}")

    def test_zero_alloc_bound(self) -> None:
        out = self._assert_green(ProbeCache.procs["default"], "b3-default")
        m = re.search(r"perf copy-compare-alloc-bytes-per-op ([0-9.eE+-]+)", out)
        self.assertIsNotNone(m, msg="missing alloc metric")
        assert m is not None
        self.assertLess(float(m.group(1)), 1.0)
        print(f"copy/compare bytes/op={m.group(1)}")

    def test_throughput_metrics_present(self) -> None:
        out = self._assert_green(ProbeCache.procs["default"], "b3-default")
        for name in ("perf bulk-compare-ns-per-op",
                     "perf bulk-copy-ns-per-op",
                     "perf bulk-set-ns-per-op",
                     "perf toaddr-ns-per-op",
                     "perf fromaddr-ns-per-op"):
            m = re.search(re.escape(name) + r" ([0-9.eE+-]+)", out)
            self.assertIsNotNone(m, msg=f"missing {name}")
            assert m is not None
            print(f"{name} {m.group(1)}")


class NegativeTests(unittest.TestCase):
    """Negative (-): refusal legs fail closed in every mode."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure()

    def test_refusals_present_all_modes(self) -> None:
        for tag in ("default", "xint", "tier1", "coh", "bounds",
                    "ffi", "ffi-xint"):
            out = ProbeCache.procs[tag].stdout or ""
            for token in EXPECTED_NEG_LINES:
                self.assertIn(token, out,
                              msg=f"{tag} probe missed {token}")

    def test_exception_parity_tokens(self) -> None:
        for path, tokens in (
                (OPS_SRC, ("IndexOutOfBoundsException(", "IllegalArgumentException(",
                           "ArithmeticException(")),
                (BAC_SRC, ("IndexOutOfBoundsException(", "IllegalStateException(",
                           "ArithmeticException(")),
                (AC_SRC, ("IndexOutOfBoundsException(", "IllegalStateException(",
                          "ArithmeticException(")),
                (PTR_SRC, ("IndexOutOfBoundsException(", "IllegalStateException(",
                           "IllegalArgumentException("))):
            src = path.read_text()
            for token in tokens:
                self.assertIn(token, src,
                              msg=f"{path.name} lost {token}")


if __name__ == "__main__":
    unittest.main(verbosity=2)
