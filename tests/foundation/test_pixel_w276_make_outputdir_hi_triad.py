#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w276-s4a): --make -i/-outputdir/-hidir/-odir parity.

Stock GHC 9.14.1 (probed): bare tops resolve through cwd then each
``-i<dirs>`` root (colon-split, ``-i=`` form, dotted ``Foo.Bar`` ->
``Foo/Bar.hs``; a lone ``-i`` clears accumulated dirs); a missing
``--make`` module answers exit 1 ``[GHC-82272] module ... cannot be
found locally``, a missing ``.hs`` file ``[GHC-49196] Can't find``,
an invalid target ``target ... is not a module name``; a blocked
``-outputdir`` (previously ignored) reports ``.o`` then ``.hi`` then
``.hie`` (odir/hidir defaulting to outputdir) before ``-stubdir``.
Regression: pre-fix all of these took exit 2 ``need one existing .hs
file`` (or ignored ``-outputdir``). Positive (+): the repaired shapes
reach the pipeline / exact banners. Negative (-): non-``--make``
missing operands keep exit 2, ``-package`` keeps package-first order.
"""
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILT = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
BANNER = "usage: jvm-unknown-java25-ghc-java"
NOTDIR = ": getModificationTime:getFileStatus: inappropriate type (Not a directory)\n"
FILES = {"Top.hs": "module Top where\nx = 1\n", "src/Top.hs": "module Top where\nx = 1\n",
         "src/Only.hs": "module Only where\nx = 1\n",
         "src/Foo/Bar.hs": "module Foo.Bar where\nz = 3\n", "afile": "", "afile2": ""}


def module_err(name):
    return ("<no location info>: error: [GHC-82272]\n"
            f"    module \u2018{name}\u2019 cannot be found locally\n\n")


class MakeOutputdirHiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all((b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac([SRC / "SourceDriver.java", SRC / "Main.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}

    def _run(self, argv):
        with tempfile.TemporaryDirectory() as tmp:
            for name, text in FILES.items():
                p = Path(tmp, name); p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text(text, encoding="utf-8")
            hi = Path(tmp, "hi"); hi.mkdir()
            stale = hi / "Top.hi"; stale.write_text("stale", encoding="utf-8")
            os.utime(stale, (0, 0))  # stale .hi: older than src/Top.hs
            return subprocess.run(["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                                  cwd=tmp, capture_output=True, text=True, timeout=120,
                                  env=self.env)

    def _exact(self, argv, rc, err):
        proc = self._run(argv)
        self.assertEqual((rc, "", err), (proc.returncode, proc.stdout, proc.stderr))

    def _reaches_pipeline(self, argv):
        proc = self._run(argv)
        self.assertNotEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn("need one existing .hs file", proc.stderr)
        self.assertNotIn(BANNER, proc.stderr)

    def test_regression_pre_fix_answers(self):
        self._reaches_pipeline(["--make", "-isrc", "-c", "Top"])
        self._exact(["--make", "-isrc", "Nope"], 1, module_err("Nope"))
        self._exact(["--make", "-outputdir", "afile", "-c", "Top.hs"], 1,
                    "afile/Top.o" + NOTDIR)

    def test_positive_import_dirs_resolve(self):
        for argv in (["--make", "-isrc:other", "-c", "Top"],
                     ["--make", "-i=src", "-c", "Top"],
                     ["--make", "-isrc", "-c", "Foo.Bar"],
                     ["--make", "-isrc", "-c", "Top.hs"],
                     ["--make", "-i", "-isrc", "-c", "Only"]):
            with self.subTest(argv=argv):
                self._reaches_pipeline(argv)

    def test_positive_stale_hi_and_bad_dirs(self):
        # Stale .hi in -hidir must not block: the make lane recompiles.
        self._reaches_pipeline(
            ["--make", "-isrc", "-hidir", "hi", "-odir", "out", "-c", "Top"])
        self._exact(["-c", "-outputdir=afile", "Top.hs"], 1, "afile/Top.o" + NOTDIR)
        self._exact(["-c", "-outputdir", "afile", "-odir", "goodout",
                     "-hidir", "goodhi", "Top.hs"], 1, "afile/Top.hie" + NOTDIR)
        self._exact(["-c", "-odir", "afile", "-hidir", "afile2", "Top.hs"], 1,
                    "afile/Top.o" + NOTDIR)
        self._exact(["-c", "-stubdir", "afile", "-odir", "afile2/sub", "Top.hs"], 1,
                    "afile2/sub/Top.o" + NOTDIR)
        self._exact(["--make", "Nope.hs"], 1,
                    "<no location info>: error: [GHC-49196] Can't find Nope.hs\n\n")
        self._exact(["--make", "-isrc", "Foo.Nope"], 1, module_err("Foo.Nope"))

    def test_negative_lanes_unchanged(self):
        for argv, spelling in ((["Nope.hs"], "Nope.hs"), (["Nope"], "Nope")):
            proc = self._run(argv)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertIn(f"need one existing .hs file, got: {spelling}", proc.stderr)
            self.assertIn(BANNER, proc.stderr)
        self._exact(["--make", "-isrc", "-i", "Only"], 1, module_err("Only"))
        self._exact(["--make", "foo"], 1,
                    "target \u2018foo\u2019 is not a module name or a source file\n")
        proc = self._run(["-package", "missing", "-c", "-outputdir", "afile", "Top.hs"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertNotIn("getModificationTime", proc.stderr)


if __name__ == "__main__":
    unittest.main()
