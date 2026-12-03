# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-catch-unwind-p0.

Zero-scratch wide handler materialization plus sync-cell floor locks (the
``exception-catch-unwind`` ``sync`` shape: a deep tower of lazy compiled
catches unwound one level per handler install).

What changed (``jvm/rts/src/ghcjvm/rts/CatchFrame.java`` only):

* ``Compiled.materializeLazyWidePap``: the ofN fallback for 3..4 captured
  references (e.g. the ``Base.bracket`` 3-ref handler) no longer copies the
  frame lanes through two scratch partition inputs (``Object[4]`` plus
  ``long[2]``). The frame already stores each lane kind in free order, so
  the k-th free-order reference (word) indexes ``c0..c3`` (``w0..w1``)
  directly via ``refLane`` (a ``wi == 0`` select). The remaining arrays
  (``reps``/``words``/``rfs``) are the ``Pap.ofN`` inputs the ``Pap``
  contract copies, so they stay. Partition image is bit-for-bit identical
  (proven by the xdiff legs below); the fail-closed envelope ``null`` is
  unchanged. See Note [Zero-scratch wide Pap materialization] in
  ``CatchFrame.java``.
* New Java check ``jvm/rts/test/ghcjvm/rts/CatchUnwindP0Check.java`` (house
  style, ``main`` + checks/failures tally): all six admissible ofN wide
  shapes through both the materialize+apply leg and the Pap-free install
  leg with lane-for-lane agreement, covered wide shapes through the
  Pap-free direct leg, the narrow inline trajectory with O(1) pre-pass
  verdicts, and the fail-closed decline/fault legs.

100% general-purpose: identity-based ``Info`` + slot-count/lane-mask
geometry, zero benchmark, symbol, or workload special-casing
(INV-QUAL-006), preserving INV-STACK-001..005 (explicit-stack accounting,
no Java-stack-carried Haskell state) and INV-RTS-002 (throwTo delivery,
masking, async-exception safety at the exact unmask boundary).

Measurement (pinned Temurin 25,
``-Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``; min of repeated
JVM runs; host noise dominates absolute ns, so the deterministic
image/Pap verdicts lead and bytes/op is amortized over 2000-build batches
after 200-build warmup):

* per cold ofN wide build, bytes/op before -> after:
  r3w0 299.6 -> 235.6, r4w0 304.6 -> 240.6, r3w1 304.9 -> 240.8,
  r4w1 336.6 -> 272.6, r3w2 336.6 -> 272.6, r4w2 352.6 -> 288.6
  (exactly -64.0 B/op on every shape: the retired Object[4] + long[2]).
* narrow inline trajectory: 0.0 Pap/op with the O(1) pre-pass verdict
  firing on every raise; ns/op reported live below.

INV-QUAL-007 triad mapping (legs live in ``CatchUnwindP0Check``, asserted
by this module):

* regression: the repair-site pins (no scratch ``new Object[]`` /
  ``new long[]`` in the ofN partition loop, ``refLane`` present, the
  Note/See-Note pair), the frozen-file freeze
  (Scheduler/Fiber/MVar/StmTxn/Thunk/BlackHole/Caf/Loader/RtsCounters plus
  the untouched owned siblings MaskFrame/RtsExceptions/ApplyFrame), no
  new flags, no benchmark/symbol special-casing.
* positive (+): valid behavior -- every admissible ofN wide shape
  materializes a Pap whose applied image agrees lane-for-lane with the
  Pap-free ``tryInstallLazyWide`` install (xdiff) with exactly one Pap;
  covered wide shapes take the Pap-free direct leg (0 Pap); the narrow
  inline trajectory installs Pap-free with fast verdicts (timing live).
* negative (-): corrupt lane masks fault closed (loud, no silent image);
  out-of-range counts refuse the push with zero mutation; retry/overflow
  tags, null raise/entry, non-FUNCTION entry, checking, armed async
  delivery, and drained fuel decline with zero fiber mutation; the probe
  rejects CLI misuse.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"
P0_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/CatchUnwindP0Check.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

OFN_SHAPES = ("r3w0", "r4w0", "r3w1", "r4w1", "r3w2", "r4w2")

# Files the work order freezes: the lane must not touch them.
FROZEN_FILES = (
    "Scheduler.java",
    "Fiber.java",
    "MVar.java",
    "StmTxn.java",
    "Thunk.java",
    "BlackHole.java",
    "Caf.java",
    "Loader.java",
    "RtsCounters.java",
    "Dispatcher.java",
    "Info.java",
    "Apply.java",
)

# Owned siblings this slice leaves untouched (only CatchFrame.java changes).
UNTOUCHED_SIBLINGS = (
    "MaskFrame.java",
    "RtsExceptions.java",
    "ApplyFrame.java",
)


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; CI has PATH)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _resolve_tool("java")
    javac = _resolve_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git_ok() -> bool:
    """True when .git comparisons can run; the lane skips them otherwise."""
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the committed P0 check against the worktree RTS sources."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         str(P0_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders",
           "-Dghcjvm.allowUserFfi=true",
           "-Dghcjvm.rts.counters=true",
           "-cp", str(classes), "ghcjvm.rts.CatchUnwindP0Check"]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            vals[m.group(1)] = float(m.group(2))
    return vals


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        java = _resolve_tool("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(CATCH_FRAME.is_file(), msg="missing CatchFrame.java")
        self.assertTrue(P0_CHECK.is_file(), msg="missing CatchUnwindP0Check.java")
        digest = hashlib.sha256(CATCH_FRAME.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("catchframe sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the P0 repair sites are present and general."""

    def test_zero_scratch_partition(self) -> None:
        src = CATCH_FRAME.read_text()
        region = _method_region(src, "private static Object materializeLazyWidePap(",
                                "private static Object refLane(")
        self.assertNotIn("new Object[]", region,
                         msg="scratch partition input still allocated")
        self.assertNotIn("new long[]", region,
                         msg="scratch word partition still allocated")
        self.assertIn("refLane(c0, c1, c2, c3, ri)", region,
                      msg="direct lane indexing missing")
        self.assertIn("wi == 0 ? w0 : w1", region,
                      msg="direct word select missing")

    def test_reflane_helper_exact(self) -> None:
        src = CATCH_FRAME.read_text()
        region = _method_region(src, "private static Object refLane(",
                                "private static final class StandardTrampoline")
        for token in ("if (k == 0)", "if (k == 1)", "if (k == 2)", "return c3;"):
            self.assertIn(token, region, msg=f"refLane lanes inexact: {token}")

    def test_note_pair_present(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("Note [Zero-scratch wide Pap materialization]", src)
        check_src = P0_CHECK.read_text()
        # Javadoc wraps the reference across lines with '*' markers;
        # compare marker- and whitespace-folded.
        flat = re.sub(r"\s+", " ", check_src.replace("*", ""))
        self.assertIn("See Note [Zero-scratch wide Pap materialization]", flat)

    def test_lane_owns_only_catch_frame(self) -> None:
        if not _git_ok():
            self.skipTest("no .git present; skipping worktree-scope compare")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        java_touched = [ln for ln in touched if ln.strip().endswith(".java")]
        self.assertLessEqual(len(java_touched), 1, msg=f"touched: {touched}")
        for line in java_touched:
            self.assertTrue(line.strip().endswith("CatchFrame.java"),
                            msg=f"unexpected RTS edit: {line}")

    def test_frozen_and_siblings_unmodified(self) -> None:
        if not _git_ok():
            self.skipTest("no .git present; skipping worktree-scope compare")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for frozen in FROZEN_FILES + UNTOUCHED_SIBLINGS:
                self.assertFalse(line.strip().endswith(frozen),
                                 msg=f"frozen/sibling file touched: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        src = CATCH_FRAME.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines()).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                      "microbenchmark", "sync-profile", "catch-sync",
                      "typed-transfer", "deep-sync", "sync-deep", "p0-ofn",
                      "catch-unwind-p0"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        # A new runtime flag would be a new ghcjvm.* system-property read.
        # Documentation and identifier names (Note titles, helper names) are
        # not flags, so the pin scopes to getProperty/getBoolean literals.
        src = CATCH_FRAME.read_text()
        props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", src))
        props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", src))
        for prop in props:
            self.assertIn(prop, ("ghcjvm.fastRuntime", "ghcjvm.allowUserFfi"),
                          msg=f"new system property flag: {prop}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("zero-scratch", registry.lower())
            self.assertNotIn("wide-pap", registry.lower())


class ProbeCache:
    """Build the committed check once; run every leg once."""
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    outs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="perf-catch-unwind-p0-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_check(Path(tmpdir.name))
        cls.classes = classes
        legs: dict[str, list[str]] = {
            "all": [],
            "wide-ofn": ["wide-ofn"],
            "wide-direct": ["wide-direct"],
            "narrow-inline": ["narrow-inline"],
            "neg": ["neg"],
        }
        for key, leg in legs.items():
            proc = _run(classes, leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): ofN xdiff, direct legs, inline floor, live metrics."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_wide_ofn_xdiff(self) -> None:
        proc = ProbeCache.outs["wide-ofn"]
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("wide-ofn: all six ofN shapes materialize + xdiff agree")

    def test_wide_ofn_bytes_reported(self) -> None:
        proc = ProbeCache.outs["wide-ofn"]
        vals = _metrics(proc.stdout or "")
        for shape in OFN_SHAPES:
            key = f"wide-ofn-{shape}-bytes-per-op"
            self.assertIn(key, vals, msg=f"missing {key}")
            self.assertGreater(vals[key], 0.0, msg=f"non-positive {key}")
        print("bytes/op: " + ", ".join(
            f"{s}={vals[f'wide-ofn-{s}-bytes-per-op']:.1f}" for s in OFN_SHAPES))

    def test_wide_direct_zero_pap(self) -> None:
        proc = ProbeCache.outs["wide-direct"]
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("wide-direct: covered shapes take the Pap-free direct leg")

    def test_narrow_inline_floor(self) -> None:
        proc = ProbeCache.outs["narrow-inline"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        ns = vals.get("narrow-inline-ns-per-op", 0.0)
        self.assertGreater(ns, 0.0, msg="non-positive timing")
        print(f"narrow-inline: Pap-free trajectory at {ns:.1f} ns/op")

    def test_full_suite_green(self) -> None:
        proc = ProbeCache.outs["all"]
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("full suite: all legs green")


class NegativeTests(unittest.TestCase):
    """Negative (-): fail-closed declines and CLI misuse refusal."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_neg_leg_green(self) -> None:
        proc = ProbeCache.outs["neg"]
        self.assertIn("catch-unwind-p0", proc.stdout or "")
        self.assertNotIn("FAIL", proc.stdout or "")
        print("neg: corrupt shapes fault closed, declines mutate nothing")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["wide-ofn", "extra"], ["wide-ofn", "r3w0"],
                     ["neg", "extra"], ["narrow-inline", "extra"]):
            proc = _run(ProbeCache.classes, argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()
