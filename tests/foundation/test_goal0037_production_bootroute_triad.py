#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production boot-route triad for scripts/production_boot_jar.sh.

Regression: a 206-doc corpus (a stale/partial pinned corpus) must refuse
before the compiler runs and emit no jar -- exactly the silent-success
risk of the ad-hoc full31 invocation this script replaces.
Positive (+): the exact pinned 207 docs + the Panic doc compile
through a fake exe:ghc recording its argv; the script emits the jar,
having invoked --target=jvm --rts-abi=production --boot-archive -j1
-o <jar> with all 207 docs then the Panic doc last.
Negative (-): extra doc (208), Panic missing/wrong-module/stale-version,
pre-existing stale output, and a failing compiler all refuse with no
success output; compiler failure retains diagnostics. Corpus module
names are the real pinned set from scripts/production_boot_modules.txt.
The fake exe stands in for GHC_JVM_EXE_GHC: no real build runs here.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/production_boot_jar.sh"
MODULES = ROOT / "scripts/production_boot_modules.txt"
PINNED = MODULES.read_text(encoding="utf-8").splitlines()
PANIC_NAME = "GHC.Internal.Prim.Panic.jstg.json"
PANIC_OK = '{"format":"jstg","version":"2.3-draft","module":{"name":"GHC.Internal.Prim.Panic"}}\n'
DOC = '{"format":"jstg","version":"2.3-draft"}\n'
FAKE_OK = "#!" + sys.executable + "\n" + r"""
from pathlib import Path
import sys, zipfile
out = Path(sys.argv[sys.argv.index("-o") + 1])
out.parents[1].joinpath("args").write_text("\n".join(sys.argv[1:]))
with zipfile.ZipFile(out, "w") as jar:
    for arg in sys.argv[1:]:
        if arg.endswith(".jstg.json"):
            owner = Path(arg).name.removesuffix(".jstg.json").replace(".", "/")
            for suffix in (".class", ".link.json"):
                jar.writestr("hs/ghc-internal/" + owner + suffix, b"fixture")
"""
FAKE_FAIL = "#!/bin/sh\necho compiler-boom >&2\nexit 3\n"


class ProductionBootRouteTriad(unittest.TestCase):
    def setUp(self):
        self.assertTrue(SCRIPT.is_file(), SCRIPT)
        self.assertEqual(len(PINNED), 207, PINNED[:3])
        self.assertEqual(PINNED, sorted(PINNED), "pinned list must be LC_ALL=C sorted")
        tmp = tempfile.TemporaryDirectory(prefix="bootroute37-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.docs = self.dir / "docs"; self.docs.mkdir()
        self.panic = self.dir / PANIC_NAME
        self.panic.write_text(PANIC_OK, encoding="utf-8")
        self.exe = self.dir / "fake-ghc"
        self.out = self.dir / "boot.jar"

    def corpus(self, n=207, extra_panic=False):
        names = [f"{m}.jstg.json" for m in PINNED]
        if n > 207:  # 208-case: real pinned set plus one extra doc
            names = names + ["Synthetic.Extra.jstg.json"]
        if extra_panic:  # Panic filename displaces the last pinned doc
            names = names[:n - 1] + [PANIC_NAME]
        for name in names[:n]:
            (self.docs / name).write_text(DOC, encoding="utf-8")

    def run_script(self, fake=FAKE_OK):
        self.exe.write_text(fake, encoding="utf-8"); self.exe.chmod(0o755)
        env = dict(os.environ,
                   GHC_JVM_EXE_GHC=str(self.exe),
                   GHC_JVM_BOOT_DOCS_DIR=str(self.docs),
                   GHC_JVM_PANIC_DOC=str(self.panic),
                   PRODUCTION_BOOT_TIMEOUT="60")
        return subprocess.run(["bash", str(SCRIPT), "--out", str(self.out)],
                              cwd=self.dir, env=env, capture_output=True,
                              text=True, timeout=60)

    def test_regression_206_docs_refuses_no_jar(self):
        self.corpus(206)
        r = self.run_script()
        self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("207", r.stderr)
        self.assertFalse(self.out.exists())

    def test_positive_207_plus_panic_exact_argv(self):
        self.corpus(207)
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertTrue(self.out.is_file() and self.out.stat().st_size > 0)
        self.assertIn("production-boot: ", r.stdout)  # sha256 receipt line
        argv = (self.dir / "args").read_text(encoding="utf-8").splitlines()
        for flag in ("--target=jvm", "--rts-abi=production", "--boot-archive", "-j1", "-o"):
            self.assertIn(flag, argv, argv)
        docs = [a for a in argv if a.endswith(".jstg.json")]
        self.assertEqual(len(docs), 208, argv)
        self.assertEqual([Path(d).name.removesuffix(".jstg.json") for d in docs[:-1]],
                         PINNED, "corpus docs must be the exact pinned 207 in order")
        self.assertEqual(Path(docs[-1]).name, PANIC_NAME)
        self.assertEqual(argv[argv.index("-o") + 1].endswith("/boot.jar"), True)

    def test_negative_corpus_and_panic_mismatches_refuse(self):
        cases = []
        self.corpus(208); cases.append("208 docs")
        r = self.run_script(); self.assertNotEqual(r.returncode, 0, cases[-1])
        self.assertFalse(self.out.exists())
        for p in self.docs.iterdir(): p.unlink()
        self.corpus(207, extra_panic=True)
        r = self.run_script(); self.assertNotEqual(r.returncode, 0, "panic in corpus")
        self.assertFalse(self.out.exists())
        for p in self.docs.iterdir(): p.unlink()
        self.corpus(207)
        self.panic.write_text('{"version":"2.0-draft","module":{"name":"GHC.Internal.Prim.Panic"}}\n')
        r = self.run_script(); self.assertNotEqual(r.returncode, 0, "stale panic version")
        self.panic.write_text('{"version":"2.3-draft","module":{"name":"Other"}}\n')
        r = self.run_script(); self.assertNotEqual(r.returncode, 0, "wrong panic module")
        self.panic.unlink()
        r = self.run_script(); self.assertNotEqual(r.returncode, 0, "panic missing")
        self.assertFalse(self.out.exists())

    def test_negative_incomplete_output(self):
        self.corpus()
        r = self.run_script(fake=FAKE_OK.replace('(".class", ".link.json")', '(".class",)'))
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("incomplete production boot archive", r.stderr)
        self.assertFalse(self.out.exists())

    def test_negative_stale_output_and_compiler_failure(self):
        self.corpus(207)
        self.out.write_text("stale\n", encoding="utf-8")
        r = self.run_script()
        self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.out.read_text(), "stale\n")  # untouched
        self.assertFalse(list(self.dir.glob(".production-boot.*")))  # exe never ran
        self.out.unlink()
        r = self.run_script(fake=FAKE_FAIL)
        self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertFalse(self.out.exists())
        self.assertIn("diagnostics retained at", r.stderr)
        log = Path(r.stderr.split("diagnostics retained at ")[1].splitlines()[0].strip())
        self.assertIn("compiler-boom", log.read_text(), "retained build log")


if __name__ == "__main__":
    unittest.main()
