#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 bootset85 triad: exact pinned-207 guard in production_boot_jar.sh.

Regression: a 207-doc corpus with one pinned name swapped for a fake
module must refuse before the compiler runs (count alone is not the
pinned set) and emit no jar.
Positive (+): the exact pinned 207 (scripts/production_boot_modules.txt)
plus the Panic doc compile through a fake exe:ghc; argv carries the
pinned docs in order, Panic last, and the jar is emitted.
Negative (-): case-variant module name, and malformed pinned inventory
(unsorted / 206 / Panic-bearing / duplicate / CR / missing file) via
pinned inventory, all refuse before the compiler runs, no jar.
All writes stay in per-test temporary directories; no real build runs.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/production_boot_jar.sh"
PINNED = (ROOT / "scripts/production_boot_modules.txt").read_text(
    encoding="utf-8").splitlines()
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


class ProductionBootset85Triad(unittest.TestCase):
    def setUp(self):
        self.assertEqual(len(PINNED), 207)
        self.assertEqual(PINNED, sorted(PINNED))
        tmp = tempfile.TemporaryDirectory(prefix="bootset85-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.docs = self.dir / "docs"; self.docs.mkdir()
        self.panic = self.dir / PANIC_NAME
        self.panic.write_text(PANIC_OK, encoding="utf-8")
        self.exe = self.dir / "fake-ghc"
        self.out = self.dir / "boot.jar"

    def corpus(self, swap=None):
        # swap: (pinned_module, replacement_filename) or None for exact set.
        for mod in PINNED:
            name = swap[1] if swap and mod == swap[0] else f"{mod}.jstg.json"
            (self.docs / name).write_text(DOC, encoding="utf-8")

    def run_script(self, modules=None):
        self.exe.write_text(FAKE_OK, encoding="utf-8"); self.exe.chmod(0o755)
        env = dict(os.environ,
                   GHC_JVM_EXE_GHC=str(self.exe),
                   GHC_JVM_BOOT_DOCS_DIR=str(self.docs),
                   GHC_JVM_PANIC_DOC=str(self.panic),
                   PRODUCTION_BOOT_TIMEOUT="60")
        script = SCRIPT
        if modules is not None:
            script = self.dir / SCRIPT.name
            shutil.copyfile(SCRIPT, script)
            shutil.copyfile(SCRIPT.with_name("_entrypoint_common.sh"), self.dir / "_entrypoint_common.sh")
            dest = self.dir / "production_boot_modules.txt"
            dest.unlink(missing_ok=True)
            if modules.exists():
                shutil.copyfile(modules, dest)
        return subprocess.run(["bash", str(script), "--out", str(self.out)],
                              cwd=self.dir, env=env, capture_output=True,
                              text=True, timeout=60)

    def assert_refused_before_compile(self, r, needle):
        self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn(needle, r.stderr)
        self.assertFalse(self.out.exists())
        self.assertFalse((self.dir / "args").exists(), "exe:ghc must not run")
        self.assertFalse(list(self.dir.glob(".production-boot.*")))

    def test_regression_swapped_name_refuses_before_compile(self):
        self.corpus(swap=(PINNED[10], "Fake.Bootset85.jstg.json"))
        r = self.run_script()
        self.assert_refused_before_compile(r, "boot corpus module set mismatch")
        self.assertIn(f"missing: {PINNED[10]}", r.stderr)
        self.assertIn("unexpected: Fake.Bootset85", r.stderr)

    def test_positive_exact_pinned_set_compiles(self):
        self.corpus()
        r = self.run_script()
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertTrue(self.out.is_file() and self.out.stat().st_size > 0)
        self.assertIn("production-boot: ", r.stdout)
        argv = (self.dir / "args").read_text(encoding="utf-8").splitlines()
        for flag in ("--target=jvm", "--rts-abi=production", "--boot-archive", "-j1"):
            self.assertIn(flag, argv, argv)
        docs = [Path(a).name.removesuffix(".jstg.json")
                for a in argv if a.endswith(".jstg.json")]
        self.assertEqual(docs[:-1], PINNED)
        self.assertEqual(docs[-1], "GHC.Internal.Prim.Panic")

    def test_negative_case_variant_name_refuses(self):
        self.corpus(swap=(PINNED[0], PINNED[0].lower() + ".jstg.json"))
        r = self.run_script()
        self.assert_refused_before_compile(r, "boot corpus module set mismatch")
        self.assertIn(PINNED[0].lower(), r.stderr)

    def test_negative_malformed_pinned_inventory_refuses(self):
        self.corpus()
        panic = "GHC.Internal.Prim.Panic"
        cases = {
            "unsorted": ([PINNED[1], PINNED[0]] + PINNED[2:], "is not sorted"),
            "206 entries": (PINNED[:206], "want exactly 207 modules, found 206"),
            "panic bearing": (sorted(PINNED[:-1] + [panic])[:207],
                              "must exclude GHC.Internal.Prim.Panic"),
            "duplicate": (sorted(PINNED[:-1] + [PINNED[0]]), "duplicate entries"),
        }
        for label, (lines, needle) in cases.items():
            with self.subTest(case=label):
                inv = self.dir / f"inventory-{label}.txt"
                inv.write_text("".join(f"{m}\n" for m in lines), encoding="utf-8")
                r = self.run_script(modules=inv)
                self.assert_refused_before_compile(r, needle)
        with self.subTest(case="CR line endings"):
            inv = self.dir / "inventory-cr.txt"
            inv.write_bytes(("\r\n".join(PINNED) + "\r\n").encode())
            self.assert_refused_before_compile(
                self.run_script(modules=inv), "contains CR line endings")
        with self.subTest(case="missing inventory file"):
            self.assert_refused_before_compile(
                self.run_script(modules=self.dir / "nope.txt"), "is missing")


if __name__ == "__main__":
    unittest.main()
