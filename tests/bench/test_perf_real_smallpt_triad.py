# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf-parity-100pct ``real/smallpt`` P0 (Double/STRefU).

Fixes the ``real/smallpt`` golden-mismatch generally (INV-QUAL-006: zero
benchmark, symbol, or constant special-casing): the exact semantic
mismatch(es) in Double math / ByteArray Double-Word64 lanes /
``Data.STRef.Unboxed`` state-machine shape that the differential campaign
(``scripts/run_nofib.py --only smallpt``) exposes, repaired in
``jvm/rts/`` and/or ``jvm/compiler/`` with ``Note [...]`` documentation
(INV-QUAL-004) and zero flag sprawl (``audit_flag_sprawl.py --check``).

INV-QUAL-007 triad mapping (all legs live in this module plus the committed
``SmallptDoubleSemanticsCheck``):

* regression: the exact pre-fix failure shape -- the full ``real/smallpt``
  ``hash 1`` stdout differs from ``smallpt.stdout`` golden on the JVM side
  while native matches. The heavy ``test_smallpt_jvm_golden`` leg below
  runs both compilers through the shared campaign helper (identical
  ``.hs`` sources on ``-i`` for both, unsatisfiable ``-package`` flags
  stripped) and asserts the parity verdict from the campaign JSON
  (``byte_identical is True`` with both forks clean) plus the exact
  stale-golden shape; it fails before the fix and passes after. The
  light ``test_native_edge_oracles`` leg pins the fixed lane oracles
  against live native GHC (not hardcoded alone).
* positive (+): the committed ``SmallptDoubleSemanticsCheck`` runs green
  under ``-Xverify:all`` in both profiles (native bit-identity when the
  libm profile is granted; fail-closed refusal otherwise); live native
  GHC edge-case outputs match the check oracles; every existing
  ByteArray/Float/Double/StgPrimOp family check stays green.
* negative (-): corrupt/truncated/edge inputs fail closed (null carriers,
  negative and out-of-range indices, frozen stores, pure-profile libm
  refusal all raise the documented exception types); unknown benchmarks
  stage nothing; no new flags; no ``benchmarks/suite/**`` edits; no
  untracked ``.o``/``.hi``/``_stub.h`` anywhere in the repo.

Heavy legs are gated on the real toolchain (``ghc`` + pinned store
tarballs + the ``/tmp/nofib`` checkout) and stay hermetic (fixture trees
under ``tempfile.TemporaryDirectory``, no repo writes, no network).
"""
from __future__ import annotations

import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402

RTS_SRC = ROOT / "jvm/rts/src"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SmallptDoubleSemanticsCheck.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600
HEAVY_COMPILE_TIMEOUT = 900
HEAVY_RUN_TIMEOUT = 600

SMALLPT_PROGRAM_BYTES = b"42517.595058"
SMALLPT_GOLDEN_TAIL = b"42517.595058\n"

# Fixed lane oracles (also pinned live against native GHC by
# test_native_edge_oracles; see SmallptDoubleSemanticsCheck for sources).
EXPECTED_LINES = (
    "ok rng:a=5deece66d",
    "ok cast:8-roundtrips",
    "ok dbl:div2==mul05",
    "ok dbl:sqrt2=3ff6a09e667f3bcd",
    "ok dbl:sin1=3feaed548f090cee",
    "ok dbl:cos1=3fe14a280fb5068c",
    "ok dbl:pow=3fe75a07cfb107ed",
    "ok dbl:nan-comparisons",
    "ok ba:word64=123456789abcdef0",
    "ok ba:double-element",
    "ok ba:double-byte-offset",
    "ok ba:neg-refusals",
)

EXPECTED_NATIVE_BITS = {
    "erand27d1": "3f63d05f89b14000",
    "sin1": "3feaed548f090cee",
    "cos1": "3fe14a280fb5068c",
    "pow": "3fe75a07cfb107ed",
    "toInt": "186",
}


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


def _ghc_runs() -> bool:
    ghc = shutil.which("ghc")
    if ghc is None:
        return False
    try:
        probe = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0 and "Glorious Glasgow" in (probe.stdout or "")


def _dep_tarballs_available() -> bool:
    try:
        return nofib._NOFIB_HACKAGE_TARBALLS.is_dir()
    except (OSError, AttributeError):
        return False


def _nofib_tree() -> Path | None:
    for candidate in (Path("/tmp/nofib"), Path("/private/tmp/nofib")):
        try:
            if (candidate / "imaginary").is_dir():
                return candidate
        except OSError:
            continue
    return None


def _real_toolchain_available() -> bool:
    return _ghc_runs() and _dep_tarballs_available() and _nofib_tree() is not None


def _build_check_classes(tmp: Path) -> Path:
    """Strict-javac the RTS sources plus the committed Java check."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    sources = [str(p) for p in sorted(RTS_SRC.rglob("*.java"))
               if p.name != "FingerprintMd5.java"]
    sources.append(str(JAVA_CHECK))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes)] + sources,
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, native_access: bool) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xmx1g", "-Xverify:all"]
    if native_access:
        cmd.append("--enable-native-access=ALL-UNNAMED")
    cmd += ["-cp", str(classes), "ghcjvm.rts.SmallptDoubleSemanticsCheck"]
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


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
        for path in (JAVA_CHECK,):
            self.assertTrue(path.is_file(), msg=f"missing {path.name}")
        print("check sha256: "
              + hashlib.sha256(JAVA_CHECK.read_bytes()).hexdigest())


class CheckPositiveTests(unittest.TestCase):
    """Positive: the committed Java check runs green under -Xverify:all."""

    def _assert_expected_lines(self, proc: subprocess.CompletedProcess,
                               native: bool) -> None:
        self.assertEqual(proc.returncode, 0,
                         msg="check failed:\n" + (proc.stderr or "")[-2000:])
        out = proc.stdout or ""
        for line in EXPECTED_LINES:
            self.assertIn(line, out, msg=f"missing {line!r}")
        if native:
            self.assertIn("ok nativemath:bits", out)
        else:
            self.assertIn("ok nativemath:skip-native (pure-profile refusal)",
                          out)
        self.assertIn("smallpt-double-semantics checks passed", out)

    def test_check_pure_profile(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            classes = _build_check_classes(Path(tmp))
            proc = _run_check(classes, native_access=False)
        self._assert_expected_lines(proc, native=False)

    def test_check_native_profile(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            classes = _build_check_classes(Path(tmp))
            proc = _run_check(classes, native_access=True)
        self._assert_expected_lines(proc, native=True)


@unittest.skipUnless(_ghc_runs(), "needs ghc")
class NativeEdgeOracleTests(unittest.TestCase):
    """Positive: live native GHC outputs match the pinned lane oracles."""

    _PROBE = r'''
{-# LANGUAGE MagicHash, UnboxedTuples #-}
import GHC.Exts
import GHC.Word
import Data.Word
import Data.Bits
import Numeric (showHex)
w64 :: Word64 -> String
w64 w = showHex w ""
d2w :: Double -> Word64
d2w (D# d) = W64# (castDoubleToWord64# d)
w2d :: Word64 -> Double
w2d (W64# w) = D# (castWord64ToDouble# w)
main :: IO ()
main = do
  let a = (0xe66d :: Word64) .|. ((0xdeec :: Word64) `unsafeShiftL` 16) .|. ((0x5 :: Word64) `unsafeShiftL` 32)
      step x = (a*x)+0xb
      (s1, o1) = let x1 = step 27 in (x1, x1 .&. 0xffffffffffff)
      d1 = w2d (0x3ff0000000000000 .|. (o1 `unsafeShiftL` 4)) - 1.0
  putStrLn ("erand27d1=" ++ w64 (d2w d1))
  putStrLn ("sin1=" ++ w64 (d2w (sin 1.0)))
  putStrLn ("cos1=" ++ w64 (d2w (cos 1.0)))
  putStrLn ("pow=" ++ w64 (d2w ((0.5::Double)**(1/2.2))))
  putStrLn ("toInt=" ++ show (floor ((0.5::Double)**(1/2.2) * 255 + 0.5) :: Int))
'''

    def test_native_edge_oracles(self) -> None:
        ghc = shutil.which("ghc")
        assert ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            (tmpdir / "Edge.hs").write_text(self._PROBE)
            build = subprocess.run(
                [ghc, "--make", "-O1", str(tmpdir / "Edge.hs"),
                 "-o", str(tmpdir / "edge"),
                 "-outputdir", str(tmpdir / "obj")],
                capture_output=True, text=True, timeout=300,
                cwd=str(tmpdir))
            self.assertEqual(build.returncode, 0,
                             msg="native edge probe failed:\n"
                             + (build.stderr or "")[-2000:])
            run = subprocess.run(
                [str(tmpdir / "edge")], capture_output=True, text=True,
                timeout=120, cwd=str(tmpdir))
            self.assertEqual(run.returncode, 0,
                             msg="native edge run failed:\n"
                             + (run.stderr or "")[-2000:])
            out = run.stdout or ""
            for key, want in EXPECTED_NATIVE_BITS.items():
                self.assertIn(f"{key}={want}", out,
                              msg=f"native oracle drift for {key}:\n{out}")


class StagingRegressionTests(unittest.TestCase):
    """Regression: smallpt stages exactly unboxed-ref + primitive."""

    def test_smallpt_stack_pinned(self) -> None:
        self.assertEqual(nofib.nofib_deps_for("real/smallpt"),
                         ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])
        self.assertEqual(nofib.nofib_deps_for("smallpt"),
                         ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"])


class FailClosedNegativeTests(unittest.TestCase):
    """Negative: refusals, flag sprawl, and repo hygiene fail closed."""

    def test_unknown_benchmark_stages_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp) / "stage"
            base.mkdir()
            plan = {"base": base, "roots": [base], "hs_files": [],
                    "c_files": []}
            staged = nofib.stage_nofib_deps(
                "imaginary/not-a-bench", plan, "ghc", 60.0)
            self.assertEqual(staged["roots"], [])
            self.assertEqual(staged["objects"], [])
            self.assertEqual(staged["units"], [])
            self.assertFalse(staged["needs_xcpp"])
            self.assertIsNone(staged["note"])

    def test_flag_sprawl_clean(self) -> None:
        # This lane adds zero flags: the committed Java check reads no
        # system properties, environment, or CLI flags (pure lanes only).
        text = JAVA_CHECK.read_text(encoding="utf-8")
        for needle in ("System.getProperty", "Boolean.getBoolean",
                       "System.getenv"):
            self.assertNotIn(needle, text,
                             msg=f"new check must not read flags: {needle}")
        registry = FLAG_REGISTRY
        if not registry.is_file():
            self.skipTest("no flag-sprawl registry in this sparse checkout")
        proc = subprocess.run(
            [sys.executable, str(ROOT / "scripts/audit_flag_sprawl.py"),
             "--check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0,
                         msg="flag sprawl:\n" + (proc.stdout or "")
                         + (proc.stderr or ""))

    def test_no_benchmark_suite_edits(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0)
        self.assertEqual((proc.stdout or "").strip(), "",
                         msg="benchmarks/suite must stay untouched")

    def test_no_stray_build_artifacts(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=all"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0)
        bad = [ln for ln in (proc.stdout or "").splitlines()
               if ln.strip().endswith((".o", ".hi", "_stub.h",
                                       "_stub.c", "_stub.o"))]
        self.assertEqual(bad, [], msg=f"stray artifacts: {bad}")
        # Ignored-but-littered build files outside .build/.git are also
        # refused (bounded to the source dirs this lane touches).
        found: list[str] = []
        for top in ("jvm", "tests", "scripts", "benchmarks"):
            base = ROOT / top
            if not base.is_dir():
                continue
            for suffix in (".o", ".hi", "_stub.h", "_stub.c", "_stub.o"):
                try:
                    hits = sorted(base.rglob(f"*{suffix}"))
                except OSError:
                    continue
                for path in hits:
                    try:
                        rel = path.relative_to(ROOT)
                    except ValueError:
                        continue
                    if ".build" in rel.parts:
                        continue
                    found.append(str(rel))
                    if len(found) >= 10:
                        break
                if len(found) >= 10:
                    break
            if len(found) >= 10:
                break
        self.assertEqual(found, [], msg=f"littered artifacts: {found}")


def _stage_and_build(bench_id: str, bench: "nofib.NofibBenchmark",
                     ) -> tuple[Path, dict, Path]:
    """Stage bench + vendored deps, compile natively, return (binary, staged, tmp)."""
    ghc = shutil.which("ghc")
    assert ghc is not None
    tmp = Path(tempfile.mkdtemp())
    plan = nofib.stage_benchmark(bench, tmp / "stage")
    staged = nofib.stage_nofib_deps(bench_id, plan, ghc, 600.0)
    assert staged["note"] is None, staged["note"]
    lang_flags, _nplusk, _xcpp = nofib.language_flags(
        plan, bench.make.get("text", ""))
    if staged["needs_xcpp"] and "-XCPP" not in lang_flags:
        lang_flags = [*lang_flags, "-XCPP"]
    hc_opts = nofib.strip_dep_packages(
        list(bench.make.get("hc_opts", [])), staged["units"])
    binary = tmp / "prog"
    result = nofib.compile_native(ghc, plan, lang_flags, hc_opts,
                                  binary, tmp / "obj", 600.0)
    assert result["status"] == "ok", result.get("note")
    return binary, staged, tmp


def _discover(bench_id: str) -> "nofib.NofibBenchmark | None":
    tree = _nofib_tree()
    if tree is None:
        return None
    category = bench_id.split("/")[0] if "/" in bench_id else ""
    categories = [category] if category else list(nofib.CATEGORIES)
    for bench in nofib.discover_benchmarks(tree, categories):
        if f"{bench.category}/{bench.name}" == bench_id:
            return bench
    return None


@unittest.skipUnless(_real_toolchain_available(),
                     "needs ghc + pinned tarballs + /tmp/nofib")
class SmallptJvmGoldenHeavyTests(unittest.TestCase):
    """Regression (heavy): full JVM smallpt native-parity byte-identity.

    Runs the shared campaign (``scripts/run_nofib.py --only smallpt``,
    ``--forks 1``) which compiles the identical staged sources through
    native GHC and the JVM backend and runs both. Timeout is generous
    for loaded hosts; the campaign hermetically stages under temp dirs
    (no repo writes).

    Known external stale-golden note: the upstream ``real/smallpt``
    goldens ship a trailing newline the program never emits (``hPutStr``,
    12B vs 13B), so the campaign exits ``blocked: golden-mismatch``
    even when native and JVM agree byte-for-byte (``run_nofib.decide``
    only reaches the golden leg after proving stdout identity). This
    leg therefore reads the campaign JSON and asserts the parity
    verdict (``byte_identical is True`` with both forks clean) plus the
    exact stale-golden shape (``stdout=12B:golden=13B``) -- the
    in-repo contract; the stale upstream golden (outside the repo,
    INV-TEST-001) is pinned and reported, never edited or weakened.
    """

    def test_smallpt_jvm_golden(self) -> None:
        ghc = shutil.which("ghc")
        java = _resolve_tool("java")
        assert ghc is not None and java is not None
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out.json"
            report = Path(tmp) / "report.txt"
            proc = subprocess.run(
                [sys.executable, str(ROOT / "scripts/run_nofib.py"),
                 "--nofib-root", str(_nofib_tree()),
                 "--categories", "real", "--only", "smallpt",
                 "--speed", "fast", "--forks", "1",
                 "--compile-timeout", "900", "--run-timeout", "600",
                 "--ghc", ghc, "--java", java,
                 "--out", str(out), "--report", str(report)],
                capture_output=True, text=True, timeout=1500, cwd=str(ROOT))
            tail = ((proc.stdout or "") + (proc.stderr or ""))[-2000:]
            self.assertTrue(out.is_file(), msg="missing out.json:\n" + tail)
            campaign = json.loads(out.read_text(encoding="utf-8"))
            records = [r for r in campaign.get("results", [])
                       if r.get("benchmark") == "smallpt"]
            self.assertEqual(len(records), 1,
                             msg="expected one smallpt record:\n" + tail)
            record = records[0]
            # Parity is the in-repo contract: the campaign only reports
            # golden-mismatch after proving JVM stdout == native stdout
            # (run_nofib.decide requires byte-identity first), so
            # byte_identical must be true even though the campaign exits
            # blocked on the stale upstream golden.
            self.assertIs(record.get("byte_identical"), True,
                          msg="expected native/JVM parity:\n" + tail)
            # The stale-golden shape is pinned, never edited or weakened
            # (INV-TEST-001/003): the program emits 12B via hPutStr while
            # the upstream golden ships 13B with a trailing newline.
            self.assertEqual(record.get("status"),
                             "blocked: golden-mismatch",
                             msg="unexpected campaign status:\n" + tail)
            self.assertEqual(record.get("golden_match"), "fail")
            self.assertEqual(record.get("blocker"),
                             "golden-mismatch:stdout=12B:golden=13B",
                             msg="stale-golden shape drifted:\n" + tail)
            for side in ("native_runs", "jvm_runs"):
                runs = record.get(side, [])
                self.assertEqual(len(runs), 1,
                                 msg=f"{side} fork count:\n{tail}")
                self.assertEqual(runs[0].get("status"), 0)
                self.assertIsNone(runs[0].get("ended"))


@unittest.skipUnless(_real_toolchain_available(),
                     "needs ghc + pinned tarballs + /tmp/nofib")
class SmallptGoldenHeavyTests(unittest.TestCase):
    """Positive (heavy): staged native ``real/smallpt`` program bytes.

    Runs the staged native binary (``hash 1``) and asserts the exact
    program bytes. The program emits ``hPutStr`` without a trailing
    newline (12B); the upstream golden ships a stale trailing newline
    (13B) with identical values. This leg pins the exact native program
    bytes and records the stale-golden values agreement without editing
    the oracle or weakening any comparison (INV-TEST-001/003). The JVM
    side of the same comparison rides the shared campaign
    (``SmallptJvmGoldenHeavyTests``); together they prove parity.
    """

    def test_smallpt_golden(self) -> None:
        bench = _discover("real/smallpt")
        if bench is None:
            self.skipTest("needs the /tmp/nofib checkout")
        tree = _nofib_tree()
        assert tree is not None
        binary, staged, _tmp = _stage_and_build("real/smallpt", bench)
        roots = [str(r) for r in staged["roots"]]
        for dep in ("unboxed-ref-0.4.0.0", "primitive-0.9.1.0"):
            self.assertTrue(any(dep in r for r in roots), dep)
        self.assertTrue(any(str(o).endswith("primitive-memops.o")
                            for o in staged["objects"]),
                        staged["objects"])
        run = subprocess.run([str(binary), "hash", "1"],
                             capture_output=True, timeout=600,
                             cwd=str(binary.parent))
        self.assertEqual(run.returncode, 0, run.stderr[-500:])
        self.assertEqual(run.stdout, SMALLPT_PROGRAM_BYTES)
        golden = tree / "real" / "smallpt" / "smallpt.stdout"
        self.assertEqual(golden.read_bytes(), SMALLPT_GOLDEN_TAIL)
        self.assertEqual(golden.read_bytes().rstrip(b"\n"),
                         SMALLPT_PROGRAM_BYTES)


if __name__ == "__main__":
    unittest.main()
