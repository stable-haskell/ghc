#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 keyset76: opt-in real 424-module archive-cap regression.

Regression: the exact probe75/probe72 Linux9 door -- 424 sorted JSTG
docs from GHC_JVM_CLOSURE_DOCS through ``--target=jvm
--rts-abi=production --boot-archive --boot-jar $BOOT -j1`` under the
existing caps (1260s CPU, 1290s wall, 11GiB via the outer sandbox;
this test imposes the CPU rlimit + wall timeout and the probe's
``+RTS -M9600m`` heap cap) -- must emit every module's class and
link manifest in canonical archive order, with no bridge entries and no staging
leakage into the jar or the working directory.
Positive (+): one synthetic .hs module through the same door emits
exactly its ordered class+manifest pair.
Negative (-): malformed .hs and a junk boot jar on the same door
refuse fail-closed: nonzero exit, empty stdout, no jar.
Opt-in only: EXE follows the GHC_JVM_EXE_GHC convention of the w300
triad; corpus and boot jar come only from GHC_JVM_CLOSURE_DOCS /
GHC_JVM_PRODUCTION_BOOT_JAR (no hardcoded paths). Writes stay in
temporary directories; the outer caller provides the sandbox.
"""
from __future__ import annotations
import json, os, subprocess, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
DOCS = Path(os.environ.get("GHC_JVM_CLOSURE_DOCS", ""))
WALL, CPU = 1290, 1260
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


def _limits():
    import resource
    soft, hard = resource.getrlimit(resource.RLIMIT_CPU)
    limit = min(n for n in (soft, hard, CPU) if n != resource.RLIM_INFINITY)
    resource.setrlimit(resource.RLIMIT_CPU, (limit, limit))


def owner(doc: Path) -> str:
    module = json.loads(doc.read_text(encoding="utf-8"))["module"]
    unit = module["unit"].replace(".", "zi")
    return f"hs/{unit}/{module['name'].replace('.', '/')}"


class ProductionKeyset76TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not EXE.is_file():
            raise unittest.SkipTest(f"missing GHC_JVM_EXE_GHC artifact: {EXE}")
        if not BOOT.is_file():
            raise unittest.SkipTest(
                f"missing GHC_JVM_PRODUCTION_BOOT_JAR artifact: {BOOT}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-keyset76-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        (cls.cwd / "BootApp.hs").write_text(HS, encoding="utf-8")
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n",
                            encoding="utf-8")
            stub.chmod(0o700)
        cls.env = {k: v for k, v in os.environ.items()
                   if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR",
                                "BOOT_ARCHIVE_JAR")}
        cls.env["PATH"] = f"{cls.shims}:{os.environ['PATH']}"
        if LIBDIR.is_dir():
            cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def run_archive(self, inputs, out, boot=None, timeout=300, ok=True):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run(
            [str(EXE), "+RTS", "-M9600m", "-RTS", "--target=jvm",
             "--rts-abi=production", "--boot-archive", "--boot-jar",
             str(boot or BOOT), "-j1", "-o", out, *[str(i) for i in inputs]],
            cwd=self.cwd, timeout=timeout, capture_output=True,
            env=self.env, preexec_fn=_limits)
        self.assertFalse((self.cwd / "hits").exists(),
                         "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[-2000:])
        if not ok:
            self.assertEqual(b"", res.stdout)
            self.assertFalse(target.exists(), "refused compile wrote a jar")
        return target

    def assert_jar(self, jar: Path, owners):
        with zipfile.ZipFile(jar) as z:
            names = z.namelist()
            classes = [n for n in names if n.endswith(".class")]
            manifests = [n for n in names if n.endswith(".link.json")]
            self.assertEqual(classes, sorted(o + ".class" for o in owners))
            self.assertEqual(manifests, sorted(o + ".link.json" for o in owners))
            allowed = set(classes) | set(manifests) | {"META-INF/MANIFEST.MF"}
            files = {n for n in names if not n.endswith("/")}
            self.assertLessEqual(files, allowed, names); self.assertEqual(names, sorted(names))
            for n in classes:
                data = z.read(n)
                self.assertTrue(data, n)
                self.assertNotIn(b"bridge/rt/", data, n)
            for n in manifests:
                self.assertTrue(json.loads(z.read(n)), n)
        self.assertFalse([n for n in names if n.startswith("bridge/")])

    def test_regression_424_doc_archive_cap(self):
        if not os.environ.get("GHC_JVM_CLOSURE_DOCS"):
            raise unittest.SkipTest(
                "set GHC_JVM_CLOSURE_DOCS to the pinned 424-doc corpus")
        self.assertTrue(DOCS.is_dir(), DOCS)
        docs = sorted(DOCS.glob("*.jstg.json"), key=lambda p: p.name)
        self.assertEqual(len(docs), 424, f"pinned corpus: {DOCS}")
        owners = [owner(d) for d in docs]
        self.assertEqual(len(set(owners)), 424)
        sub = self.cwd / "big"; sub.mkdir(exist_ok=True)
        cwd, self.cwd = self.cwd, sub
        try:
            jar = self.run_archive(docs, "closure.jar", timeout=WALL)
            self.assert_jar(jar, owners)
            self.assertEqual(sorted(p.name for p in sub.iterdir()),
                             ["closure.jar"], "staging leakage in cwd")
        finally:
            self.cwd = cwd

    def test_positive_small_hs_control_same_door(self):
        jar = self.run_archive(["BootApp.hs"], "small.jar")
        self.assert_jar(jar, ["hs/main/BootApp"])

    def test_negative_malformed_and_junk_boot_refuse(self):
        (self.cwd / "Bad.hs").write_text(
            "module Bad where\nentry :: Int\nentry = \n", encoding="utf-8")
        self.run_archive(["Bad.hs"], "bad.jar", ok=False)
        junk = self.cwd / "junk.jar"; junk.write_bytes(b"not a jar" * 64)
        self.run_archive(["BootApp.hs"], "junkout.jar", boot=junk, ok=False)


if __name__ == "__main__":
    unittest.main()
