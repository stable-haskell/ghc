#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 phase72: GHC_JVM_ARCHIVE_TIMING=1 phase timers on the
production with-archive door. Regression: timed direct compile emits
ordered start/end lines (plans, manifests, roundtrip, classes per
owner+bytes, assembly, verification). Positive (+): --make -c door
times identically and the jar runs beside boot.jar; default-off and
non-"1" values keep stderr clean. Negative (-): malformed source and
a junk boot jar refuse fail-closed with no jar."""
from __future__ import annotations
import os, re, shutil, subprocess, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
HS = """{-# LANGUAGE MagicHash #-}
module BootApp where
import GHC.Exts (Int(I#), Int#)
{-# NOINLINE bump #-}
bump :: Int -> Int
bump x = x + 1
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry x = case bump (I# x) of I# y -> y
"""
PREFIX = b"ghc-jvm-archive-timing:"
PHASES = ["plans", "manifests", "roundtrip", "classes", "assembly", "verification"]


class ProductionPhase72TimingTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"),
                          (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-phase72-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "BootApp.hs").write_text(HS, encoding="utf-8")
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.base_env = {k: v for k, v in os.environ.items()
                        if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR", "BOOT_ARCHIVE_JAR",
                                     "GHC_JVM_ARCHIVE_TIMING")}
        cls.base_env["PATH"] = f"{cls.shims}:{os.environ['PATH']}"
        if LIBDIR.is_dir():
            cls.base_env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def run_exe(self, argv, out, timing=None):
        target = self.cwd / out
        if target.exists(): target.unlink()
        env = dict(self.base_env)
        if timing is not None:
            env["GHC_JVM_ARCHIVE_TIMING"] = timing
        res = subprocess.run([str(EXE), *argv], cwd=self.cwd, timeout=300,
                             capture_output=True, env=env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        return res, target

    def direct(self, out, timing="1", src="BootApp.hs", boot="boot.jar", ok=True):
        res, target = self.run_exe(
            ["--target=jvm", "--rts-abi=production", "--boot-archive",
             "--boot-jar", boot, "-o", out, src], out, timing)
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout)
            self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def make_c(self, out):
        res, target = self.run_exe(
            ["--make", "-c", "--target=jvm", "--rts-abi=production",
             "--boot-jar", "boot.jar", "-o", out, "BootApp.hs"], out, "1")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertTrue(target.is_file())
        return res

    # --make production doors additionally bracket boot-index,
    # preflight and capture ahead of the archive phases (w295
    # GhcdMain testsuite-path timing sites); the direct door does not.
    MAKE_PREFIX = ["boot-index", "preflight", "capture"]

    @staticmethod
    def timing_lines(stderr):
        return [ln for ln in stderr.splitlines() if ln.startswith(PREFIX)]

    def assert_phase_sequence(self, stderr, prefix=()):
        lines = self.timing_lines(stderr)
        events = []
        for ln in lines:
            text = ln.decode("utf-8", "replace")
            m = re.fullmatch(
                r"ghc-jvm-archive-timing: event=(start|end) phase=((?:boot-index)|\w+)"
                r"(?: owner=(\S+))? t_ns=(\d+)"
                r"(?: elapsed_ns=(\d+)(?: bytes=(\d+))?)?", text)
            self.assertIsNotNone(m, text)
            events.append(m.groups())
        self.assertEqual([(g[1], g[0]) for g in events],
                         [(p, e) for p in list(prefix) + PHASES
                          for e in ("start", "end")])
        classes_end = [g for g in events if g[1] == "classes" and g[0] == "end"]
        self.assertEqual(len(classes_end), 1)
        self.assertEqual(classes_end[0][2], "hs/main/BootApp")
        self.assertGreater(int(classes_end[0][5]), 0)
        for g in events:
            if g[0] == "end":
                self.assertIsNotNone(g[4], g)
        return lines

    def run_entry(self, jar, x):
        res = subprocess.run(
            [str(self.jdk / "java"), "-cp", "rts.jar:boot.jar:.",
             "ghcjvm.rts.Main", "--boot-jar", "boot.jar", jar, "BootApp.entry", str(x)],
            cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:1000])
        return res.stdout.decode().strip()

    def test_regression_timed_direct_door(self):
        res = self.direct("timed.jar")
        lines = self.assert_phase_sequence(res.stderr)
        self.assertEqual(len(lines), 2 * len(PHASES))
        self.assertEqual(b"", res.stdout)
        with zipfile.ZipFile(self.cwd / "timed.jar") as jar:
            self.assertIn("hs/main/BootApp.class", jar.namelist())
        self.assertEqual(self.run_entry("timed.jar", 41), "42")

    def test_positive_make_c_door_and_default_off(self):
        res = self.make_c("makec.jar")
        self.assert_phase_sequence(res.stderr, prefix=self.MAKE_PREFIX)
        self.assertEqual(self.run_entry("makec.jar", -1), "0")
        for timing in (None, "0", "yes", ""):
            with self.subTest(timing=timing):
                res = self.direct("off.jar", timing=timing)
                self.assertNotIn(PREFIX, res.stderr)
                self.assertEqual(b"", res.stdout)

    def test_negative_malformed_and_junk_boot_refuse(self):
        (self.cwd / "Bad.hs").write_text(
            "module Bad where\nentry :: Int\nentry = \n", encoding="utf-8")
        self.direct("bad.jar", src="Bad.hs", ok=False)
        (self.cwd / "junk.jar").write_bytes(b"not a jar" * 64)
        self.direct("junkout.jar", boot="junk.jar", ok=False)


if __name__ == "__main__":
    unittest.main()
