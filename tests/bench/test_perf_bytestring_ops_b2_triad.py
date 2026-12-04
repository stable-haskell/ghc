# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(parity-100pct) P0 (bytestring-scan-alloc,
bytearray-compare-copy, json-parse-render bulk lanes).

What changed (behavior-preserving, 100% general-purpose, INV-QUAL-006):

* ``jvm/rts/src/ghcjvm/rts/ByteArrayOps.java``: the non-atomic bulk
  ``Object`` overloads (``set``/``copy``/``compare``/``elemIndex``) validate
  exactly once into locals instead of delegating to the typed overloads
  (which re-validated every carrier). The overlap probe reads the cached
  locals, and ``compare`` keeps the previous
  carrier/offset/carrier/offset/length refusal order, so exception order
  and every ByteArray lane verdict are unchanged. See
  ``Note [Single-validation Object overloads]``.
* ``jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java``: ``tryPackShort``
  stages the spine into a thread-local ``byte[]`` in a single pass and
  moves it with one bulk ``copyFromSegment`` instead of one
  per-byte ``writeInt8`` (up to 512 monitor acquisitions) per pack; the
  one-argument shape walks the spine once instead of count-then-pack.
  Refusal verdicts are unchanged. See ``Note [Single-pass staging pack]``.
* ``ByteArray.java``, ``Addr*.java``, ``Scheduler.java``, and
  ``benchmarks/suite/**`` are untouched: every safety/bounds/pinned/
  frozen/overflow contract lives in the unmodified ``ByteArray`` lanes.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the two ``Note`` pins plus their ``See Note`` links, the
  scope freeze (only lane-owned files may change), the no-benchmark-literal
  scan, the no-new-flag scan, hot-helper inline-size pins, bulk
  compare/copy/pack/scan throughput smoke caps, and the zero-alloc
  invariant on aligned and unaligned slices.
* positive (+): the committed ``PerfByteStringOpsB2Check`` runs green
  under ``-Xverify:all`` in default, ``-Xint`` + user-FFI/counters, and
  ``checkPrimBounds`` modes (empty, 1B, odd-length, 64B+, pinned vs
  unpinned, overlapping copy, prefix/mismatch boundaries, UTF-8/ASCII
  scan, exact-cap and counted/uncounted packs).
* negative (-): negative offset/len, ``offset + len`` int/long overflow,
  out-of-bounds, frozen mutation, and null carriers fail closed with the
  exact GHC RTS exceptions; the ``memcpy range overlap`` refusal fires
  only under ``-Dghcjvm.checkPrimBounds=true``.
"""
from __future__ import annotations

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
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfByteStringOpsB2Check.java"
OPS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
PACK_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java"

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
    "ByteStringOps.java",
    "ByteStringPackOps.java",
    "PerfByteStringOpsB2Check.java",
    "test_perf_bytestring_ops_b2_triad.py",
)

# Sibling-owned / RTS-core / harness files this lane must never touch.
FORBIDDEN_TOUCHED = (
    "ByteArray.java",
    "Addr.java",
    "AddrCopyOps.java",
    "AddrPointerAtomicOps.java",
    "Scheduler.java",
    "Fiber.java",
    "ListOps.java",
    "ThreadObserveOps.java",
    "AllocationCharge.java",
    "BytePackIntrinsic",
)

EXPECTED_INLINE_LINES = (
    "inline-pack-set-object",
    "inline-pack-copy-object",
    "inline-pack-compare-object",
    "inline-pack-elemindex-object",
    "inline-pack-trypackshort",
    "inline-pack-stagespine",
    "inline-pack-tryindexbyte",
)

EXPECTED_POS_LINES = (
    "pos-compare-eq-300-up",
    "pos-compare-empty-pp",
    "pos-compare-word-boundary-diff",
    "pos-compare-unaligned-diff7",
    "pos-copy-full-300-p",
    "pos-copy-len65-u",
    "pos-set-fill",
    "pos-scan-ascii-colon",
    "pos-scan-utf8-continuation",
    "pos-scan-unaligned-p3",
    "pos-pack-512cb",
    "pos-pack-512ux",
    "pos-pack-513-declines",
)

EXPECTED_NEG_LINES = (
    "neg-compare-neg-off",
    "neg-copy-neg-len",
    "neg-set-neg-off",
    "neg-scan-neg-len",
    "neg-compare-long-overflow",
    "neg-compare-int-overflow",
    "neg-copy-long-overflow",
    "neg-set-int-overflow",
    "neg-scan-long-overflow",
    "neg-compare-past-end",
    "neg-copy-past-end",
    "neg-set-past-end",
    "neg-scan-past-end",
    "neg-frozen-set",
    "neg-frozen-copy-dst",
    "neg-frozen-write",
    "neg-null-compare",
    "neg-null-scan",
    "neg-wrong-carrier",
    "neg-pack-neg-len",
    "neg-pack-over-long",
)

EXPECTED_PERF_LINES = (
    "perf bulk-compare-ns-per-op",
    "perf bulk-copy-ns-per-op",
    "perf bulk-scan-ns-per-op",
    "perf pack512-ns-per-op",
    "perf scan-compare-alloc-bytes-per-op",
)


def _java_runs() -> bool:
    return JAVA.is_file() and JAVAC.is_file()


def _git_repo() -> bool:
    proc = subprocess.run(["git", "rev-parse", "--is-inside-work-tree"],
                          cwd=str(ROOT), capture_output=True, text=True,
                          timeout=60)
    return proc.returncode == 0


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


def _run_java(cp: str, main: str, extra: list[str]) -> subprocess.CompletedProcess:
    cmd = [str(JAVA), "-Xmx384m", "-Xverify:all", *extra,
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    proc_default: subprocess.CompletedProcess | None = None
    proc_int: subprocess.CompletedProcess | None = None
    proc_bounds: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls._ready:
            return
        assert _java_runs(), "temurin 25 java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="bytestring-ops-b2-run-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_rts_classes(Path(tmpdir.name))
        cp = str(cls.classes)
        cls.proc_default = _run_java(cp, "ghcjvm.rts.PerfByteStringOpsB2Check", [])
        cls.proc_int = _run_java(cp, "ghcjvm.rts.PerfByteStringOpsB2Check",
                                 ["-Xint", "-Dghcjvm.allowUserFfi=true",
                                  "-Dghcjvm.rts.counters=true"])
        cls.proc_bounds = _run_java(cp, "ghcjvm.rts.PerfByteStringOpsB2Check",
                                    ["-Dghcjvm.checkPrimBounds=true"])
        cls._ready = True


class RegressionTests(unittest.TestCase):
    """Regression: pins, scope freeze, and spec-hygiene scans."""

    def test_note_pins(self) -> None:
        ops = OPS_SRC.read_text()
        self.assertIn("Note [Single-validation Object overloads]", ops)
        self.assertGreaterEqual(
            ops.count("See Note [Single-validation Object overloads]"), 4,
            msg="bulk overloads must link the Note")
        pack = PACK_SRC.read_text()
        self.assertIn("Note [Single-pass staging pack]", pack)
        self.assertGreaterEqual(
            pack.count("See Note [Single-pass staging pack]"), 1,
            msg="tryPackShort must link the Note")
        # The per-byte locked write lane is gone from the hot loop: exactly
        # one bulk transfer site remains.
        self.assertNotIn("arr.writeInt8", pack)
        self.assertIn("copyFromSegment", pack)
        self.assertNotIn("countSpine", pack)

    def test_scope_frozen(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (scope compare skipped)")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src",
             "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip()]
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

    def test_no_benchmark_special_casing(self) -> None:
        for path in (OPS_SRC, PACK_SRC, RTS_CHECK):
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
                          "perfname", "benchname", "bytestringbuilder",
                          "builderbinary", "jsonparserender", "hotmethods",
                          "perfname", "scanalloc", "comparecopy"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        for path in (OPS_SRC, PACK_SRC):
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
        tmpdir = tempfile.TemporaryDirectory(prefix="bytestring-ops-b2-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_rts_classes(Path(tmpdir.name))
        self.assertTrue(
            (classes / "ghcjvm/rts/PerfByteStringOpsB2Check.class").is_file())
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
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        assert ProbeCache.proc_bounds is not None
        out_d = self._assert_green(ProbeCache.proc_default, "b2-default")
        out_i = self._assert_green(ProbeCache.proc_int, "b2-xint")
        out_b = self._assert_green(ProbeCache.proc_bounds, "b2-bounds")
        for token in (EXPECTED_INLINE_LINES + EXPECTED_POS_LINES
                      + EXPECTED_NEG_LINES + EXPECTED_PERF_LINES):
            self.assertIn(token, out_d, msg=f"default probe missed {token}")
            self.assertIn(token, out_i, msg=f"xint probe missed {token}")
            self.assertIn(token, out_b, msg=f"bounds probe missed {token}")
        m = re.search(r"perfb2-bytestring-ops checks=(\d+) failures=(\d+)", out_d)
        self.assertIsNotNone(m, msg="missing summary line")
        assert m is not None
        self.assertEqual(int(m.group(2)), 0)
        self.assertGreaterEqual(int(m.group(1)), 100)
        print(f"b2 probe cases passed: {m.group(1)}")

    def test_overlap_mode_split(self) -> None:
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        assert ProbeCache.proc_bounds is not None
        out_d = ProbeCache.proc_default.stdout or ""
        out_i = ProbeCache.proc_int.stdout or ""
        out_b = ProbeCache.proc_bounds.stdout or ""
        for out, tag in ((out_d, "default"), (out_i, "xint")):
            self.assertIn("ok pos-overlap-forward-memmove", out,
                          msg=f"{tag} missed forward memmove")
            self.assertIn("ok pos-overlap-backward-memmove", out,
                          msg=f"{tag} missed backward memmove")
            self.assertIn("ok neg-overlap-allowed-by-default", out,
                          msg=f"{tag} missed allowed-by-default")
        self.assertIn("ok neg-overlap-refused", out_b)
        self.assertIn("ok pos-overlap-skipped-bounds-mode", out_b)

    def test_zero_alloc_bound(self) -> None:
        assert ProbeCache.proc_default is not None
        out = ProbeCache.proc_default.stdout or ""
        m = re.search(r"perf scan-compare-alloc-bytes-per-op ([0-9.eE+-]+)", out)
        self.assertIsNotNone(m, msg="missing alloc metric")
        assert m is not None
        self.assertLess(float(m.group(1)), 1.0)
        print(f"scan/compare bytes/op={m.group(1)}")

    def test_throughput_metrics_present(self) -> None:
        assert ProbeCache.proc_default is not None
        out = ProbeCache.proc_default.stdout or ""
        for name in ("perf bulk-compare-ns-per-op",
                     "perf bulk-copy-ns-per-op",
                     "perf bulk-scan-ns-per-op",
                     "perf pack512-ns-per-op"):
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
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        assert ProbeCache.proc_bounds is not None
        for tag, proc in (("default", ProbeCache.proc_default),
                          ("xint", ProbeCache.proc_int),
                          ("bounds", ProbeCache.proc_bounds)):
            assert proc is not None
            out = proc.stdout or ""
            for token in EXPECTED_NEG_LINES:
                self.assertIn(token, out,
                              msg=f"{tag} probe missed {token}")

    def test_exception_parity_tokens(self) -> None:
        ops = OPS_SRC.read_text()
        for token in ("IndexOutOfBoundsException(",
                      "IllegalArgumentException(", "ArithmeticException("):
            self.assertIn(token, ops)


if __name__ == "__main__":
    unittest.main(verbosity=2)
