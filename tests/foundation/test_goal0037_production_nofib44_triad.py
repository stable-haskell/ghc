#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nofib44 triad: JVM .hs production default is exe:ghc.
Regression: an unrequested JVM campaign defaulted to the legacy warm
Java batch driver and started it implicitly. Positive (+): default
resolves to exe-ghc, compiles via ExeGhcDriver against the production
boot jar, bridges pixel's GHC_JVM_EXE, discovers a staged boot jar as
pixel.sh does. Negative (-): stale pins, conflicts, malformed env
fail closed with no legacy fallback.
"""
from __future__ import annotations
import hashlib
import json
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "benchmarks" / "harness"))
import boot_archive_stamp as stamp  # noqa: E402
import compile_adapters as ca  # noqa: E402
import run_nofib as rn  # noqa: E402
ENV_KEYS = ("GHC_JVM_USE_EXE_GHC", "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_EXE",
            "GHC_JVM_EXE_GHC", "GHC_JVM_PRODUCTION_BOOT_JAR")

class FakeExeDriver:
    made: list = []
    def __init__(self, entry=None, production_boot_jar=None):
        self.production_boot_jar = production_boot_jar
        FakeExeDriver.made.append(self)
    def start(self):
        return {}
    def compile(self, sources, output, **_kw):
        Path(output).write_bytes(b"PK\x03\x04fake-production-jar")
        return {"provenance": {"production_boot_jar": str(self.production_boot_jar),
                                "production_boot_sha256": "0" * 64}}

class ProductionDefaultTest(unittest.TestCase):
    def setUp(self):
        self.saved_env = {k: os.environ.get(k) for k in ENV_KEYS}
        self.saved_use, self.saved_root = rn._USE_EXE_GHC, rn.BUILD_ROOT
        self.tmp = tempfile.TemporaryDirectory(prefix="nofib44-")
        self.addCleanup(self.tmp.cleanup)
        self.work = Path(self.tmp.name)
        for k in ENV_KEYS:
            os.environ.pop(k, None)
        FakeExeDriver.made = []
        self.addCleanup(self._restore)
    def _restore(self):
        for k, v in self.saved_env.items():
            os.environ.pop(k, None) if v is None else os.environ.__setitem__(k, v)
        rn._USE_EXE_GHC, rn.BUILD_ROOT = self.saved_use, self.saved_root
    def _plan(self):
        src = self.work / "Main.hs"
        src.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        return {"main": src, "hs_files": [src], "lhs_unlit": {},
                "roots": [str(self.work)], "c_files": []}
    def _fake(self):
        orig = rn.ExeGhcDriver
        rn.ExeGhcDriver = FakeExeDriver
        self.addCleanup(setattr, rn, "ExeGhcDriver", orig)
    def test_regression_default_is_production(self):
        self.assertTrue(rn.resolve_use_exe_ghc(rn.build_parser().parse_args([])))
    def test_positive_compile_via_exe_ghc(self):
        boot = self.work / "production-boot.jar"
        boot.write_bytes(b"PK\x03\x04boot")
        os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"] = str(boot)
        rn._USE_EXE_GHC = True
        self._fake()
        out = self.work / "program.jar"
        res = rn.compile_jvm(None, "imaginary/fib", self._plan(), [],
                             self.work, out, 60.0)
        self.assertEqual((res["status"], res["compiler"]), ("ok", "jvm-exe-ghc"))
        self.assertTrue(out.stat().st_size > 0)
        self.assertEqual(FakeExeDriver.made[0].production_boot_jar, boot)
    def test_positive_discovery_and_pixel_env_bridge(self):
        build = self.work / ".build"
        staged = build / "production-boot.jar"
        staged.parent.mkdir(parents=True)
        staged.write_bytes(b"PK\x03\x04boot")
        rn.BUILD_ROOT = build
        self.assertEqual(rn.resolve_production_boot_jar(), staged)
        self.assertEqual(os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"], str(staged))
        exe = self.work / "stage1-ghc"
        exe.write_text("#!/bin/sh\n"); exe.chmod(0o755)
        os.environ.pop("GHC_JVM_PRODUCTION_BOOT_JAR", None)
        os.environ["GHC_JVM_EXE"] = str(exe)
        rn.bridge_exe_ghc_env()
        self.assertEqual(os.environ["GHC_JVM_EXE_GHC"], str(exe))
        self.assertEqual(rn.resolve_exe_ghc(), exe)
    def test_positive_explicit_legacy_only(self):
        os.environ["GHC_JVM_USE_EXE_GHC"] = "0"
        self.assertFalse(rn.resolve_use_exe_ghc(rn.build_parser().parse_args([])))
        os.environ.pop("GHC_JVM_USE_EXE_GHC")
        for argv in (["--backend-driver", "java-compiler"], ["--legacy-java-compiler"]):
            self.assertFalse(rn.resolve_use_exe_ghc(rn.build_parser().parse_args(argv)))
    def test_negative_conflicts_and_malformed_env(self):
        for argv in (["--use-exe-ghc", "--legacy-java-compiler"],
                     ["--backend-driver", "java-compiler", "--use-exe-ghc"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ValueError):
                    rn.resolve_use_exe_ghc(rn.build_parser().parse_args(argv))
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "bogus"
        with self.assertRaises(ValueError):
            rn.resolve_use_exe_ghc(rn.build_parser().parse_args([]))
        os.environ.pop("GHC_JVM_BACKEND_DRIVER")
        os.environ["GHC_JVM_USE_EXE_GHC"] = "maybe"
        with self.assertRaises(ValueError):
            rn.resolve_use_exe_ghc(rn.build_parser().parse_args([]))
    def test_negative_missing_boot_jar_no_fallback(self):
        os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"] = str(self.work / "absent.jar")
        rn._USE_EXE_GHC = True
        self._fake()
        holder = {"driver": "legacy-sentinel"}
        res = rn.compile_jvm(holder, "imaginary/fib", self._plan(), [],
                             self.work, self.work / "p.jar", 60.0)
        self.assertEqual(res["status"], "missing-prerequisite")
        self.assertEqual((FakeExeDriver.made, holder["driver"]), ([], "legacy-sentinel"))
        empty = self.work / "empty.jar"; empty.write_bytes(b"")
        os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"] = str(empty)
        with self.assertRaises(ca.CompileRefused):
            rn.resolve_production_boot_jar()
    def test_nofib_sh_dry_run_routes(self):
        if not Path("/bin/bash").exists():
            self.skipTest("bash unavailable")
        rev = subprocess.run(["git", "rev-parse", "HEAD"], cwd=ROOT,
                             capture_output=True, text=True, check=True, timeout=15).stdout.strip()
        exe = self.work / "ghc"; exe.write_text("#!/bin/sh\n"); exe.chmod(0o755)
        boot = self.work / "production-boot.jar"; boot.write_bytes(b"PK\x03\x04boot")
        base = dict(os.environ, GHC_JVM_EXE=str(exe),
                    GHC_JVM_PRODUCTION_BOOT_JAR=str(boot))
        for k in ("GHC_JVM_USE_EXE_GHC", "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_EXE_GHC"):
            base.pop(k, None)
        script = str(ROOT / "scripts" / "nofib.sh")
        def dry(extra, env):
            return subprocess.run(["bash", script, f"temurin-jar@{rev}", "fast",
                                   "--dry-run", "--allow-dirty", "--allow-no-git", *extra],
                                  cwd=ROOT, env=env, capture_output=True, text=True, timeout=120)
        prod = dry([], base)
        self.assertEqual(prod.returncode, 0, prod.stderr[-500:])
        self.assertIn("--use-exe-ghc", prod.stdout)
        self.assertIn("BACKEND_DRIVER=exe-ghc", prod.stdout)
        # Only the explicitly selected old driver needs a legacy receipt.
        # Keep this synthetic tree separate from the checkout's actual build.
        old = self.work / "legacy"
        receipt = old / "boot-archive" / "validation-receipt.json"
        receipt.parent.mkdir(parents=True)
        # A revision alone cannot validate a legacy snapshot. Use the
        # relocatable schema with an actual index and hashed document.
        legacy_env = dict(base, ENTRYPOINT_BUILD_ROOT=str(old))
        receipt.write_text(json.dumps({"commit": rev}))
        invalid = dry(["--legacy-java-compiler"], legacy_env)
        self.assertNotEqual(invalid.returncode, 0)
        self.assertIn("stale/unverifiable", invalid.stderr)
        profile = {"dbroot": "bootlib", "target": "jvm-unknown-java25", "version": "9.14"}
        doc = receipt.parent / "Example.jstg.json"
        doc.write_text(json.dumps({"module": {"name": "Example", "unit": "example"}}))
        index = receipt.parent / "bootlib.index.json"
        index.write_text(json.dumps({
            "schema": 1, "profile": profile,
            "docs": [{"path": doc.name, "sha256": hashlib.sha256(doc.read_bytes()).hexdigest()}],
        }))
        receipt.write_text(json.dumps({
            "schema": 1, **profile, "docs": 1,
            "index_sha256": hashlib.sha256(index.read_bytes()).hexdigest(),
        }))
        jar = boot.read_bytes()
        (receipt.parent / "boot-archive.jar").write_bytes(jar)
        evidence = stamp.stamp_evidence_text(
            f"producer fixture\narchive_sha256: {hashlib.sha256(jar).hexdigest()}\n"
            f"output_bytes: {len(jar)}\n", stamp.compute_digests(ROOT))
        (receipt.parent / "producer-evidence.txt").write_text(evidence)
        legacy = dry(["--legacy-java-compiler"], legacy_env)
        self.assertEqual(legacy.returncode, 0, legacy.stderr[-500:])
        self.assertIn("--legacy-java-compiler", legacy.stdout)
        self.assertIn("BACKEND_DRIVER=java-compiler", legacy.stdout)
        doc.write_bytes(b"changed")
        drift = dry(["--legacy-java-compiler"], legacy_env)
        self.assertNotEqual(drift.returncode, 0)
        self.assertIn("stale/unverifiable", drift.stderr)
        stale = dry([], dict(base, GHC_JVM_EXE=str(self.work / "absent-ghc")))
        self.assertNotEqual(stale.returncode, 0)

if __name__ == "__main__":
    unittest.main()
