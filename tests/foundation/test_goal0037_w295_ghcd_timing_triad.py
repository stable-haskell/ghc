#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 295 GhcdMain testsuite-path timing triad.

Regression: a failed pinned frontend on the --make production
(-c) door still emits the capture end timing line (and the
boot-index/preflight ends before it) despite the nonzero exit,
with the parse diagnostic preserved and no jar written.
Positive (+): a valid --make -c compile brackets boot-index,
preflight, capture ahead of the archive phases and the jar runs;
default-off and non-"1" values keep stderr free of timing lines.
Negative (-): a junk boot jar refuses fail-closed after the
boot-index end line, with no capture phase and no jar; a canonical
duplicate root refuses fail-closed in preflight after its end
line, with no capture phase and no output.
"""
from __future__ import annotations
import os, re, shutil, subprocess, tempfile, unittest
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
LINE_RE = re.compile(
    r"ghc-jvm-archive-timing: event=(start|end) phase=((?:boot-index)|\w+)"
    r"(?: owner=(\S+))? t_ns=(\d+)"
    r"(?: elapsed_ns=(\d+)(?: bytes=(\d+))?)?")
ARCHIVE_PHASES = ["plans", "manifests", "roundtrip", "classes",
                  "assembly", "verification"]
MAKE_PREFIX = ["boot-index", "preflight", "capture"]


class GhcdTimingW295TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"),
                          (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-w295-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")):
            shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "BootApp.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "Bad.hs").write_text(")\n", encoding="utf-8")
        (cls.cwd / "junk.jar").write_bytes(b"not a jar" * 64)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n",
                            encoding="utf-8")
            stub.chmod(0o700)
        cls.base_env = {k: v for k, v in os.environ.items()
                        if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR",
                                     "BOOT_ARCHIVE_JAR",
                                     "GHC_JVM_ARCHIVE_TIMING")}
        cls.base_env["PATH"] = f"{cls.shims}:{os.environ['PATH']}"
        if LIBDIR.is_dir():
            cls.base_env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def make_c(self, out, timing="1", src="BootApp.hs", boot="boot.jar",
               srcs=None, out_dir=None):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        env = dict(self.base_env)
        if timing is not None:
            env["GHC_JVM_ARCHIVE_TIMING"] = timing
        argv = [str(EXE), "--make", "-c", "--target=jvm",
                "--rts-abi=production", "--boot-jar", boot]
        # -o admits exactly one root (its shape refusal precedes
        # preflight); --out-dir admits many roots, so canonical
        # duplicates reach the timed preflight bracket.
        if out_dir is not None:
            argv += ["--out-dir", out_dir]
        else:
            argv += ["-o", out]
        argv += list(srcs) if srcs is not None else [src]
        res = subprocess.run(
            argv,
            cwd=self.cwd, timeout=300, capture_output=True, env=env)
        self.assertFalse((self.cwd / "hits").exists(),
                         "external tool invoked")
        return res, target

    @staticmethod
    def events(stderr):
        out = []
        for ln in stderr.splitlines():
            if not ln.startswith(PREFIX):
                continue
            m = LINE_RE.fullmatch(ln.decode("utf-8", "replace"))
            assert m is not None, ln
            out.append((m.group(2), m.group(1)))
        return out

    def assert_sequence(self, stderr, phases):
        self.assertEqual(self.events(stderr),
                         [(p, e) for p in phases for e in ("start", "end")])

    def run_entry(self, jar, x):
        res = subprocess.run(
            [str(self.jdk / "java"), "-cp", "rts.jar:boot.jar:.",
             "ghcjvm.rts.Main", "--boot-jar", "boot.jar", jar,
             "BootApp.entry", str(x)],
            cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:1000])
        return res.stdout.decode().strip()

    def test_regression_failed_frontend_logs_capture_end(self):
        res, target = self.make_c("bad.jar", src="Bad.hs")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(b"", res.stdout)
        self.assertFalse(target.exists(), "refused compile wrote a jar")
        self.assertIn(b"parse error", res.stderr)
        self.assert_sequence(res.stderr, MAKE_PREFIX)

    def test_positive_timed_make_c_and_default_off(self):
        res, target = self.make_c("timed.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertTrue(target.is_file())
        self.assertEqual(b"", res.stdout)
        self.assert_sequence(res.stderr, MAKE_PREFIX + ARCHIVE_PHASES)
        self.assertEqual(self.run_entry("timed.jar", 41), "42")
        for timing in (None, "0", "yes", ""):
            with self.subTest(timing=timing):
                res, target = self.make_c("off.jar", timing=timing)
                self.assertEqual(res.returncode, 0, res.stderr[:2000])
                self.assertTrue(target.is_file())
                self.assertNotIn(PREFIX, res.stderr)
                self.assertEqual(b"", res.stdout)
                self.assertEqual(self.run_entry("off.jar", 1), "2")

    def test_negative_junk_boot_refuses_after_boot_index_end(self):
        res, target = self.make_c("junkout.jar", boot="junk.jar")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(b"", res.stdout)
        self.assertFalse(target.exists(), "refused compile wrote a jar")
        self.assert_sequence(res.stderr, ["boot-index"])
        res, target = self.make_c("junkoff.jar", timing=None,
                                  boot="junk.jar")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertNotIn(PREFIX, res.stderr)
        self.assertFalse(target.exists())

    def test_negative_duplicate_root_refuses_after_preflight_end(self):
        # Two spellings of one canonical root: the timed preflight
        # refuses after its end line, before capture and any write.
        dup = ("BootApp.hs", "./BootApp.hs")
        res, target = self.make_c("dup.jar", srcs=dup, out_dir="dupout")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(b"", res.stdout)
        self.assertIn(b"duplicate root", res.stderr)
        self.assertIn(b"are the same file", res.stderr)
        self.assertFalse(target.exists(), "refused compile wrote a jar")
        self.assertFalse((self.cwd / "dupout").exists())
        self.assert_sequence(res.stderr, ["boot-index", "preflight"])
        res, target = self.make_c("dupoff.jar", timing=None, srcs=dup,
                                  out_dir="dupout")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(b"", res.stdout)
        self.assertIn(b"duplicate root", res.stderr)
        self.assertIn(b"are the same file", res.stderr)
        self.assertNotIn(PREFIX, res.stderr)
        self.assertFalse(target.exists())
        self.assertFalse((self.cwd / "dupout").exists())


if __name__ == "__main__":
    unittest.main()
