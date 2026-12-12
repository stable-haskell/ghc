#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 production-output triad for ExeGhcDriver (adapter only; real
compiler/verifier exercised separately). Regression: stale output + exit 0
+ no fresh jar refuses, stale kept. Negative: partial/nonzero and invalid
ZIP refuse, stale kept. Positive: valid JarMain+entry.json jar lands only
after completion. Absolute exe/boot paths and a changed cwd throughout.
"""
from __future__ import annotations
import json, sys, tempfile, unittest, zipfile
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "benchmarks/harness"))
import compile_adapters as ca  # noqa: E402
STALE = b"user-stale-jar-bytes"
ENTRY_JSON = {"schema": 1, "declaring_module": "Main", "io": True,
              "entry": {"entity": "binding", "module": ":Main", "name": "main",
                        "ns": "v", "unit": "main"}}
def write_valid_jar(path: Path) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w") as jar:
        jar.writestr("META-INF/MANIFEST.MF",
                     "Manifest-Version: 1.0\nMain-Class: ghcjvm.rts.JarMain\n\n")
        jar.writestr("ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbejar-main")
        jar.writestr("META-INF/ghcjvm/entry.json", json.dumps(ENTRY_JSON))
class ProductionOutputTriadTest(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="g37-freshout40-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        self.work = self.root / "changed-cwd"; self.work.mkdir()
        self.src = self.work / "Main.hs"
        self.src.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        self.exe = self.root / "abs" / "ghc"; self.exe.parent.mkdir()
        self.exe.write_text("#!/bin/sh\nexit 99\n"); self.exe.chmod(0o755)
        self.boot = self.root / "abs" / "boot-archive.jar"
        self.boot.write_bytes(b"production-boot-bytes")
        self.output = self.root / "out" / "app.jar"
        self.calls: list = []; self.during: list = []
    def fake_run(self, behavior: str):
        def run(argv, **kw):
            self.calls.append((list(argv), dict(kw)))
            target = Path(argv[argv.index("-o") + 1])
            if not target.is_absolute():
                target = Path(kw.get("cwd") or ".") / target
            target.parent.mkdir(parents=True, exist_ok=True)
            if behavior == "partial":
                target.write_bytes(b"PK\x03\x04partial")
                return SimpleNamespace(returncode=3, stdout=b"", stderr=b"partial boom")
            if behavior == "invalid":
                target.write_bytes(b"not a zip at all")
                return SimpleNamespace(returncode=0, stdout=b"", stderr=b"")
            if behavior == "bridge":
                write_valid_jar(target)
                with zipfile.ZipFile(target, "a") as jar:
                    jar.writestr("bridge/rt/Main.class", b"bridge")
                return SimpleNamespace(returncode=0, stdout=b"", stderr=b"")
            if behavior == "valid":
                write_valid_jar(target)
                self.during.append(self.output.read_bytes() if self.output.is_file() else None)
                return SimpleNamespace(returncode=0, stdout=b"", stderr=b"")
            return SimpleNamespace(returncode=0, stdout=b"", stderr=b"")
        return run
    def compile(self, behavior: str, output: Path | None = None):
        driver = ca.ExeGhcDriver(exe_ghc=self.exe, production_boot_jar=self.boot,
                                 entry="main")
        with mock.patch.object(ca.subprocess, "run", self.fake_run(behavior)):
            return driver.compile([self.src], output or self.output, cwd=self.work)
    def check_caller_contract(self) -> None:
        argv, kw = self.calls[-1]
        self.assertEqual(kw.get("cwd"), str(self.work))
        self.assertEqual(argv[0], str(self.exe))
        self.assertIn("--target=jvm", argv); self.assertIn("--rts-abi=production", argv)
        boot = argv[argv.index("--boot-jar") + 1]
        self.assertEqual(boot, str(self.boot)); self.assertTrue(Path(boot).is_absolute())
        self.assertEqual(argv[argv.index("--entry") + 1], "main")
        self.assertEqual(argv[-1], str(self.src))
    def seed_stale(self) -> None:
        self.output.parent.mkdir(parents=True); self.output.write_bytes(STALE)
    def test_regression_stale_output_zero_exit_refused_and_preserved(self):
        self.seed_stale()
        with self.assertRaisesRegex(ca.CompileFailed, r"production compile left no fresh output \(stale output refused\)"):
            self.compile("none")
        self.assertEqual(self.output.read_bytes(), STALE); self.check_caller_contract()
    def test_negative_partial_write_nonzero_exit_refused_and_preserved(self):
        self.seed_stale()
        with self.assertRaisesRegex(ca.CompileFailed, r"exit=3.*partial boom"):
            self.compile("partial")
        self.assertEqual(self.output.read_bytes(), STALE)
        orphan = self.root / "out" / "orphan.jar"
        with self.assertRaises(ca.CompileFailed):
            self.compile("partial", orphan)
        self.assertFalse(orphan.exists())
    def test_negative_invalid_zip_zero_exit_refused_and_preserved(self):
        self.seed_stale()
        with self.assertRaisesRegex(ca.CompileFailed, r"exit=0"):
            self.compile("invalid")
        self.assertEqual(self.output.read_bytes(), STALE)
    def test_negative_bridge_refused(self):
        self.seed_stale()
        with self.assertRaisesRegex(ca.CompileFailed, "unexpected bridge"):
            self.compile("bridge")
        self.assertEqual(self.output.read_bytes(), STALE)

    def test_positive_fresh_valid_jar_overwrites_only_after_completion(self):
        self.seed_stale(); result = self.compile("valid")
        self.assertEqual(result["status"], "ok")
        self.assertEqual(result["argv"], self.calls[-1][0])
        self.assertEqual(self.during, [STALE])
        self.assertNotEqual(self.output.read_bytes(), STALE)
        with zipfile.ZipFile(self.output) as jar:
            self.assertIn("ghcjvm/rts/JarMain.class", jar.namelist())
            self.assertEqual(json.loads(jar.read("META-INF/ghcjvm/entry.json")), ENTRY_JSON)
            self.assertIn("Main-Class: ghcjvm.rts.JarMain", jar.read("META-INF/MANIFEST.MF").decode())
        self.check_caller_contract()
if __name__ == "__main__":
    unittest.main()
