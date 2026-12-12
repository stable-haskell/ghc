#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 fiblive48 triad: canonical Suite37 fib via the pinned stage1
exe:ghc door against a same-source native oracle (suiterun46 recipe).
Regression: tier-1 fib compiles from benchmarks/suite/tier1/fib/Main.hs via
compile_cell(compiler="jvm-exe-ghc", use_exe_ghc=True) with staged sources
byte-identical to the repo. Positive (+): seeds 42/43 (--n 12 --iterations 1
--warmup 0) sandboxed JVM stdout equals native stdout per seed, seeds differ.
Negative (-): no GHC_JVM_PRODUCTION_BOOT_JAR -> missing-prerequisite naming
the variable, no jar. Live gate: GHC_JVM_FIBLIVE48=1 (exe/boot/java from the
caller's env, passed through; missing prerequisites fail closed).
"""
from __future__ import annotations
import importlib.util, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
LIVE = os.environ.get("GHC_JVM_FIBLIVE48") == "1"
BOOT_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"
CELL = {"id": "fib", "tier": 1, "path": "tier1/fib", "variant": "default", "parameters": {"n": 26}}
COMPILE_T, NATIVE_BUILD_T, NATIVE_RUN_T, JVM_RUN_T = 265, 100, 30, 90
def _load_bench():
    spec = importlib.util.spec_from_file_location("fiblive48_bench", ROOT / "scripts/run_native_vs_jvm_bench.py")
    mod = importlib.util.module_from_spec(spec); sys.modules[spec.name] = mod
    spec.loader.exec_module(mod); return mod
bench = _load_bench()
def sandbox_profile(work: Path) -> str:
    q = lambda p: json.dumps(str(p))  # noqa: E731
    home = Path.home()
    back = f'(allow file-read* (subpath {q(work)}))' if work.is_relative_to(home) else ""
    return ('(version 1)(allow default)(deny network*)(deny file-write*)'
            f'(allow file-write* (subpath {q(work)}) (literal "/dev/null")){back}'
            f'(deny file-read* (subpath {q(home)}))')
def compile_fib(out_dir: Path, java: str) -> dict:
    return bench.compile_cell(dict(CELL), compiler="jvm-exe-ghc", opt="O1", out_dir=out_dir,
        repo_root=ROOT, native_ghc=None, stage1=None, stage2_jar=None, java=java,
        artifact="jar", profile="native", timeout_s=COMPILE_T, use_exe_ghc=True)
def manifest(families) -> dict: return {"families": families}
FIB_FAMILY = {"id": "fib", "tier": 1, "path": "tier1/fib", "variants": ["default"], "parameters": {"n": 26}}
class FibLive48OfflineTest(unittest.TestCase):
    def test_regression_canonical_selection_and_source(self):
        m = manifest([FIB_FAMILY, {"id": "other", "tier": 2, "path": "tier2/other", "variants": ["default"], "parameters": {}}])
        self.assertEqual(bench.select_cells(m, tier="1", only=["fib"]), [CELL])
        if (ROOT / "benchmarks/suite/manifest.json").is_file():  # full checkouts only
            self.assertEqual(bench.select_cells(bench.load_manifest(), tier="1", only=["fib"]), [CELL])
        with tempfile.TemporaryDirectory(prefix="fiblive48-src-") as td:
            src = bench.resolve_cell_source(dict(CELL), Path(td))
        self.assertEqual(src, ROOT / "benchmarks/suite/tier1/fib/Main.hs")
        self.assertIn(b"fib (n - 1) + fib (n - 2)", src.read_bytes())
    def test_positive_selection_bounds_and_sandbox(self):
        m = manifest([FIB_FAMILY])
        self.assertEqual(bench.select_cells(m, tier="1", only=["absent"]), [])
        self.assertEqual(bench.select_cells(m, tier="9", only=["fib"]), [])
        with tempfile.TemporaryDirectory(prefix="fiblive48-sb-") as td:
            work, profile = Path(td), None
            profile = sandbox_profile(work)
        self.assertIn("(deny network*)", profile)
        self.assertIn(f'(allow file-write* (subpath {json.dumps(str(work))})', profile)
        self.assertIn(f'(deny file-read* (subpath {json.dumps(str(Path.home()))}))', profile)
        self.assertNotIn(str(ROOT), profile)
    def test_negative_missing_boot_refuses_no_jar(self):
        with tempfile.TemporaryDirectory(prefix="fiblive48-neg-") as td, mock.patch.dict(os.environ):
            os.environ.pop(BOOT_ENV, None)
            rec = compile_fib(Path(td), shutil.which("java") or "java")
        self.assertEqual(rec["status"], "missing-prerequisite", rec)
        self.assertIn(BOOT_ENV, rec.get("note", ""), rec)
        self.assertEqual(list(Path(td).rglob("program.jar")), [])
@unittest.skipUnless(LIVE, "opt-in only: GHC_JVM_FIBLIVE48=1 for real run")
class FibLive48LiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.exe = Path(os.environ.get("GHC_JVM_EXE_GHC") or os.environ.get("GHC_JVM_EXE", ROOT / ".build/goal0037/stage1/ghc"))
        cls.boot_raw = os.environ.get(BOOT_ENV, "")
        jh = os.environ.get("JAVA_HOME", "")
        cls.java = str(Path(jh) / "bin/java") if jh else (shutil.which("java") or "")
        cls.sandbox = shutil.which("sandbox-exec") or ""
        for label, ok in (("stage1 ghc/stage1", cls.exe.is_file() and os.access(cls.exe, os.X_OK)
                           and (cls.exe.name, cls.exe.parent.name) == ("ghc", "stage1")),
                          (BOOT_ENV, bool(cls.boot_raw.strip()) and Path(cls.boot_raw).is_file()),
                          ("java", bool(cls.java) and Path(cls.java).is_file() and os.access(cls.java, os.X_OK)),
                          ("sandbox-exec", Path(cls.sandbox).is_file() if cls.sandbox else False)):
            if not ok: raise AssertionError(f"missing prerequisite for fiblive48: {label}")
        cls.boot = Path(cls.boot_raw)
        cls._tmp = tempfile.TemporaryDirectory(prefix="g37-fiblive48-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.work = Path(cls._tmp.name).resolve(); cls.profile = sandbox_profile(cls.work)
    def sandboxed(self, argv, cwd, timeout):
        return subprocess.run([self.sandbox, "-p", self.profile, *argv], cwd=cwd, timeout=timeout, capture_output=True)
    def test_regression_live_fib_matches_native_oracle_both_seeds(self):
        patcher = mock.patch.dict(os.environ, {"GHC_JVM_EXE_GHC": str(self.exe), BOOT_ENV: str(self.boot)})
        patcher.start(); os.environ.pop("GHCRTS", None); self.addCleanup(patcher.stop)
        rec = compile_fib(self.work, self.java)
        self.assertEqual(rec["status"], "ok", rec); self.assertEqual(rec["compiler"], "jvm-exe-ghc", rec)
        self.assertEqual(Path(rec["exe_ghc"]).resolve(), self.exe.resolve(), rec)
        self.assertEqual(rec["exe_ghc_sha256"], bench.sha256_file(self.exe), rec)
        self.assertEqual(Path(rec["production_boot_jar"]).resolve(), self.boot.resolve(), rec)
        self.assertEqual(rec["production_boot_jar_sha256"], bench.sha256_file(self.boot), rec)
        build = self.work / "build/fib/default/jvm-exe-ghc/O1"; jar = build / "program.jar"
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, rec)
        self.assertEqual(rec["artifact_sha256"], bench.sha256_file(jar), rec)
        staging = build / "full-backend-staging"
        self.assertEqual((staging / "Main.hs").read_bytes(), (ROOT / "benchmarks/suite/tier1/fib/Main.hs").read_bytes())
        self.assertEqual((staging / "BenchmarkHarness.hs").read_bytes(), (ROOT / "benchmarks/harness/BenchmarkHarness.hs").read_bytes())
        ref = build / "ref"; ref.mkdir()
        tail = lambda r: (r.stdout + r.stderr)[-2000:]  # noqa: E731
        pinned = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        self.assertTrue(pinned, "pinned native GHC required")
        self.assertNotEqual(Path(pinned).resolve(), self.exe.resolve())
        native = subprocess.run([pinned, "-O1", "-outputdir", str(ref), f"-i{staging}", str(staging / "Main.hs"), "-o", str(ref / "fib")], cwd=build, timeout=NATIVE_BUILD_T, capture_output=True)
        self.assertEqual(native.returncode, 0, tail(native))
        outputs = {}
        for seed in (42, 43):
            args = ["--n", "12", "--seed", str(seed), "--iterations", "1", "--warmup", "0"]
            nat = self.sandboxed([str(ref / "fib"), *args], build, NATIVE_RUN_T)
            self.assertEqual(nat.returncode, 0, (seed, tail(nat)))
            jvm = self.sandboxed([self.java, "-Xverify:all", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "--enable-native-access=ALL-UNNAMED", "-Xmx256m", f"-Djava.io.tmpdir={build}", "-jar", str(jar), *args], build, JVM_RUN_T)
            self.assertEqual(jvm.returncode, 0, (seed, tail(jvm)))
            self.assertTrue(jvm.stdout.strip(), (seed, tail(jvm)))
            self.assertEqual(jvm.stdout, nat.stdout, seed); outputs[seed] = jvm.stdout
        self.assertNotEqual(outputs[42], outputs[43])
    def test_negative_live_missing_boot_refuses_no_jar(self):
        out = self.work / "noboot"
        with mock.patch.dict(os.environ):
            os.environ.pop(BOOT_ENV, None); rec = compile_fib(out, self.java)
        self.assertEqual(rec["status"], "missing-prerequisite", rec)
        self.assertIn(BOOT_ENV, rec.get("note", ""), rec)
        self.assertEqual(list(out.rglob("program.jar")), [])
if __name__ == "__main__":
    unittest.main()
