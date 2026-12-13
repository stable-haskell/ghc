#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 conf98: conformance JVM lane via unified production exe:ghc.
Behavioural triad through public jvm_run_record/jvm_capture_bytes with the
build step and sandboxed launcher faked in a tempdir (no compiler/JVM run).
Regression: ghc_jvm.build (retired Java compiler) is never called.
Positive: exact --boot-archive argv over jvm_hs_sources, pinned-libdir env,
deadline, preserved ghcjvm.rts.Main JAR Module.entry launch (+stack-limit).
Negative: missing exe, bad opt, libdir mismatch, build fail, timeout and
jar-less success fail closed with no launch.
"""
from __future__ import annotations
import importlib.util, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod
class Conf98TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = _load("conformance_lib")
        cls.runner = _load("run_conformance")
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="conf98-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.src = self.root / "case"
        self.src.mkdir()
        (self.src / "Mod.hs").write_text("module Mod where\nentry x = x\n", encoding="utf-8")
        (self.src / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        self.exe = self.root / "fake-ghc"
        self.exe.write_text("#!/bin/sh\nexit 99\n", encoding="utf-8")
        self.exe.chmod(0o755)
        self.libdir = self.root / "libdir"
        self.libdir.mkdir()
        self.builds: list[dict] = []
        self.launches: list[dict] = []
    def _case(self, args="7", flags=()):
        return self.lib.Case(feature="harness", name="Conf98", case_dir=None,
            source_dir=self.src, expected_root=self.root / "expected",
            opt_levels=("-O0", "-O1"), args=args, timeout_s=60,
            oracle_mode="stdout", observes=("value",),
            owner_goal="goal0037-conf98", jvm_entry="Mod.entry", runtime_flags=flags)
    def _fake_build(self, rc=0, stderr=b"", write_jar=True):
        def run(argv, cwd=None, timeout=None, env=None):
            self.builds.append({"argv": list(argv), "cwd": Path(cwd), "timeout": timeout,
                "env": dict(env or {}), "copied": sorted(p.name for p in Path(cwd).glob("*.hs"))})
            if write_jar: Path(argv[argv.index("-o") + 1]).write_bytes(b"jar")
            return SimpleNamespace(returncode=rc, stdout=b"", stderr=stderr)
        return run
    def _fake_launch(self, status=0, stdout=b"42\n"):
        def launch(classpath, main, opts, args, inputs, **kw):
            self.launches.append({"classpath": list(classpath), "main": main,
                "opts": list(opts), "args": list(args), "inputs": list(inputs), "controls": kw})
            return self.runner.jvm_sandbox.Record(status=status, stdout=stdout,
                stderr=b"", ended=None, fatal_error_report=None)
        return launch
    def _patched(self, build=None, launch=None, env=None):
        environ = {"EXE_GHC": str(self.exe), "GHC_JVM_EXE_GHC": "",
            "GHC_LIBDIR": str(self.libdir), "GHC_JVM_GHC_LIBDIR": str(self.libdir), **(env or {})}
        return (mock.patch.dict(os.environ, environ),
            mock.patch.object(self.runner.procgroup, "run", build or self._fake_build()),
            mock.patch.object(self.runner.ghc_jvm, "launch", launch or self._fake_launch()),
            mock.patch.object(self.runner.ghc_jvm, "build",
                side_effect=AssertionError("retired Java compiler used")))
    def _run(self, case, level="-O1", build=None, launch=None, env=None):
        p0, p1, p2, p3 = self._patched(build, launch, env)
        with p0, p1, p2, p3: return self.runner.jvm_run_record(case, level)
    def test_regression_real_procgroup_libdir_discovery(self):
        # procgroup.run returns text by default. Use the real transport here.
        with mock.patch.dict(os.environ, GHC_LIBDIR="", GHC_JVM_GHC_LIBDIR=""):
            self.exe.write_text('#!/bin/sh\n[ "$1" = --print-libdir ] || exit 2\n'
                                'printf "%s\\n" "$(dirname "$0")/libdir"\n')
            self.assertEqual(self.runner._production_libdir("case", self.exe), self.libdir)
            for output in ("relative", "/tmp\n/second", "", "/"):
                self.exe.write_text(f"#!/bin/sh\necho '{output}'\n" +
                                    ("exit 1\n" if output == "/" else ""))
                with self.assertRaises(self.lib.ConformanceError):
                    self.runner._production_libdir("case", self.exe)
    def test_regression_production_boot_archive_argv_and_launch(self):
        p0, p1, p2, p3 = self._patched()
        with p0, p1, p2, p3:
            self.assertEqual(self.runner.jvm_capture_bytes(self._case(), "-O1"), b"42\n")
        self.assertEqual(len(self.builds), 1)
        build = self.builds[0]
        self.assertEqual(build["argv"][:5], [str(self.exe), "--target=jvm",
            "--rts-abi=production", "--boot-archive", "-O1"])
        self.assertEqual(build["argv"][5], "-o")
        jar = Path(build["argv"][6])
        self.assertEqual((jar.name, jar.parent.name), ("program.jar", "out"))
        self.assertEqual(build["argv"][7:], ["Mod.hs"])  # jvm_hs_sources only
        self.assertEqual(build["copied"], ["Mod.hs"])
        self.assertEqual(build["cwd"], jar.parent.parent)
        self.assertEqual(build["timeout"], 60)
        self.assertEqual(build["env"]["GHC_JVM_GHC_LIBDIR"], str(self.libdir))
        launch = self.launches[0]
        self.assertEqual(launch["classpath"], [self.runner.ghc_jvm.RTS_JAR])
        self.assertEqual(launch["main"], "ghcjvm.rts.Main")
        self.assertEqual(launch["args"], [str(jar), "Mod.entry", "7"])
        self.assertEqual(launch["inputs"], [jar])
        self.assertEqual(launch["controls"], {"timeout": 60, "cpu_seconds": 240})
    def test_positive_stack_limit_and_default_arg(self):
        flags = ("+RTS", "-K8m", "-RTS")
        slots = self.lib.stack_slots_from_runtime_flags(flags)
        self._run(self._case(args="", flags=flags), level="-O0")
        args = self.launches[0]["args"]
        self.assertEqual(args[:2], ["--stack-limit", str(slots)])
        self.assertEqual(args[-2:], ["Mod.entry", "0"])
        self.assertEqual(self.builds[0]["argv"][4], "-O0")
    def test_negative_fail_closed(self):
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self._run(self._case(), env={"EXE_GHC": str(self.root / "absent")})
        self.assertIn("exe:ghc not found", str(ctx.exception))
        with self.assertRaises(self.lib.ConformanceError):
            self._run(self._case(), level="-O9")
        with self.assertRaises(self.lib.ConformanceError):
            self._run(self._case(), env={"GHC_LIBDIR": str(self.root)})
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self._run(self._case(), build=self._fake_build(rc=3, stderr=b"boom"))
        self.assertIn("boom", str(ctx.exception))
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self._run(self._case(), build=self._fake_build(write_jar=False))
        self.assertIn("no program.jar", str(ctx.exception))
        def slow(argv, **kw): raise subprocess.TimeoutExpired(argv, kw.get("timeout"))
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self._run(self._case(), build=slow)
        self.assertIn("timed out", str(ctx.exception))
        self.assertEqual(self.launches, [])
if __name__ == "__main__":
    unittest.main()
