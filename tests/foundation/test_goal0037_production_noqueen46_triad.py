#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 noqueen46: pinned NoFib ``imaginary/queens`` end to end.

Regression: the successful smoke (production ``run_nofib.compile_jvm``,
args 4/8 vs native oracle) lived only in a scratch script. Positive (+):
opt-in live run compiles the pinned source that way and runs native/JVM
sandboxed; both print exactly ``2``/``92``. Negative (-): missing/empty
production boot jar refuses before any driver exists -- no fallback.
Live legs: ``GHC_JVM_TEST_NOQUEEN46=1`` + existing env (boot jar,
exe:ghc, ``PINNED_GHC``, java). No timing; writes stay in temp.
"""
from __future__ import annotations
import os, platform, shutil, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import run_nofib as rn  # noqa: E402
OPT_IN = "GHC_JVM_TEST_NOQUEEN46"
EXPECTED = {"4": b"2\n", "8": b"92\n"}
COMPILE_TIMEOUT, NATIVE_TIMEOUT, RUN_TIMEOUT = 270.0, 120.0, 90.0
ENV_KEYS = (OPT_IN, "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_EXE", "GHC_JVM_EXE_GHC",
            "GHC_JVM_USE_EXE_GHC", "GHC_JVM_BACKEND_DRIVER", "PINNED_GHC")


class LiveQueensTest(unittest.TestCase):

    @classmethod
    def setUpClass(cls):
        if os.environ.get(OPT_IN) != "1":
            raise unittest.SkipTest(f"opt-in: set {OPT_IN}=1 to run live queens")
        if platform.system() != "Darwin" or not Path("/usr/bin/sandbox-exec").is_file():
            raise unittest.SkipTest("sandbox-exec unsupported on this host")
        cls.saved, cls.saved_use = {k: os.environ.get(k) for k in ENV_KEYS}, rn._USE_EXE_GHC
        cls.addClassCleanup(cls._restore)
        tmp = tempfile.TemporaryDirectory(prefix="noqueen46-")
        cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name).resolve()
        rn.bridge_exe_ghc_env()
        try:
            rn.resolve_exe_ghc(); cls.boot = rn.resolve_production_boot_jar()
        except rn.CompileRefused as exc:
            raise unittest.SkipTest(str(exc)) from exc
        if not rn.resolve_use_exe_ghc(rn.build_parser().parse_args([])):
            raise unittest.SkipTest("production exe:ghc route not selected")
        rn._USE_EXE_GHC = True
        cls.native_ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc") or ""
        if not Path(cls.native_ghc).is_file():
            raise unittest.SkipTest(f"native oracle ghc unavailable: {cls.native_ghc!r}")
        cls.java, cls.jdk = rn.resolve_java()
        if not (Path(cls.java).is_file() or shutil.which(cls.java)):
            raise unittest.SkipTest("java unavailable (set JAVA_HOME)")
        bench = next(b for b in rn.discover_benchmarks(rn.discover_nofib_root(), ["imaginary"])
                     if b.name == "queens")
        cls.bench = bench
        cls.plan = rn.stage_benchmark(bench, cls.work / "stage", group=rn.is_group_child(bench))
        cls.flags, _, _ = rn.language_flags(cls.plan, bench.make["text"])
        cls.hc_opts = list(bench.make.get("hc_opts", []))
        cls.out_jar = cls.work / "program.jar"
        cls.jvm_compile = rn.compile_jvm(None, "imaginary/queens", cls.plan, cls.flags,
                                         cls.work, cls.out_jar, COMPILE_TIMEOUT, hc_opts=cls.hc_opts)
        cls.out_bin = cls.work / "queens-native"
        cls.native_compile = rn.compile_native(cls.native_ghc, cls.plan, cls.flags, cls.hc_opts,
                                               cls.out_bin, cls.work / "native-obj", NATIVE_TIMEOUT)
        if cls.jvm_compile["status"] == "ok" and cls.native_compile["status"] == "ok":
            cls.runs = {a: (cls._run_native(a), cls._run_jvm(a)) for a in EXPECTED}

    @classmethod
    def _restore(cls):
        rn._USE_EXE_GHC = cls.saved_use
        for k, v in cls.saved.items():
            os.environ.pop(k, None) if v is None else os.environ.__setitem__(k, v)

    @classmethod
    def _launch(cls, argv, readable, cpu, jdk):
        rec, _ms = rn.launch_program(argv, readable=readable, stdin_path=None,
                                     timeout=RUN_TIMEOUT, cpu_seconds=cpu,
                                     jdk=jdk, home=cls.work)
        return rec

    @classmethod
    def _run_native(cls, arg):
        return cls._launch([str(cls.out_bin), arg], rn.native_readable(cls.out_bin),
                           int(RUN_TIMEOUT), None)

    @classmethod
    def _run_jvm(cls, arg):
        return cls._launch([*rn.jvm_argv(cls.java, cls.out_jar), arg],
                           [cls.out_jar, *cls.plan["roots"]],
                           rn.jvm_cpu_seconds(RUN_TIMEOUT), cls.jdk)

    def test_regression_same_pinned_upstream_source(self):
        self.assertEqual(self.plan["main"].read_bytes(), (self.bench.directory / "Main.hs").read_bytes())

    def test_positive_production_compile_record(self):
        self.assertEqual(self.jvm_compile["status"], "ok", self.jvm_compile)
        self.assertEqual(self.jvm_compile["compiler"], "jvm-exe-ghc")
        self.assertTrue(self.out_jar.is_file() and self.out_jar.stat().st_size > 0)
        self.assertEqual(Path(self.jvm_compile["production_boot_jar"]).resolve(), self.boot.resolve())
        self.assertEqual(self.native_compile["status"], "ok", self.native_compile)

    def test_positive_native_vs_jvm_exact_distinct_outputs(self):
        self.assertEqual((self.jvm_compile["status"], self.native_compile["status"]), ("ok", "ok"),
                         (self.jvm_compile, self.native_compile))
        for arg, want in EXPECTED.items():
            native, jvm = self.runs[arg]
            for rec in (native, jvm):
                self.assertEqual((rec.status, rec.ended), (0, None),
                                 (arg, rec.stderr[-500:]))
            self.assertEqual(native.stdout, want, arg)
            self.assertEqual(jvm.stdout, want, arg)
        self.assertNotEqual(self.runs["4"][1].stdout, self.runs["8"][1].stdout)


class MissingBootTest(unittest.TestCase):
    """Cheap negative leg: always on, refuses before compile."""

    def test_negative_missing_boot_refuses_before_compile_no_fallback(self):
        saved = {k: os.environ.get(k) for k in ENV_KEYS}
        saved_use = rn._USE_EXE_GHC
        self.addCleanup(lambda: (setattr(rn, "_USE_EXE_GHC", saved_use),
                                 [os.environ.pop(k, None) if v is None else
                                  os.environ.__setitem__(k, v) for k, v in saved.items()]))
        with tempfile.TemporaryDirectory(prefix="noqueen46-neg-") as td:
            work = Path(td)
            src = work / "Main.hs"
            src.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
            plan = {"main": src, "hs_files": [src], "lhs_unlit": {}, "roots": [str(work)], "c_files": []}
            made = []
            class ExplodingDriver:
                def __init__(self, *a, **kw):
                    made.append(True)
                    raise AssertionError("driver constructed despite missing boot")
            orig = rn.ExeGhcDriver
            rn.ExeGhcDriver = ExplodingDriver
            self.addCleanup(setattr, rn, "ExeGhcDriver", orig)
            rn._USE_EXE_GHC = True
            (work / "empty.jar").write_bytes(b"")  # second case exists but empty
            for boot in (work / "absent.jar", work / "empty.jar"):
                os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"] = str(boot)
                jar = work / "program.jar"
                res = rn.compile_jvm(None, "imaginary/queens", plan, [], work, jar, 60.0)
                self.assertEqual(res["status"], "missing-prerequisite", (boot, res))
                self.assertFalse(jar.exists(), boot)
            self.assertEqual(made, [])


if __name__ == "__main__":
    unittest.main()
