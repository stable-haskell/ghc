#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ccstage150 triad: checked-C .c/.h copies in staged .run.

Regression: upstream testlib symlinks every fixture (incl. the
checked-C .c companion and the .h its .hs declares) from the staged
source dir into .run; the adapter refuses those outward symlinks.
Positive (+): on the exe-ghc JAR route with GHC_JVM_TEST_C_INDEX
set, the staged driver's existing force_copy also copies generic
.c/.h regular inputs (real pinned T23034 files included) while
upstream opts.copy_files/wasm32 arms stay retained.
Negative (-): index unset/blank, non-exe-ghc lane, .C/.H/dirs and
all other sources keep symlink staging; anchor drift/duplication or
a missing driver leaves the staged copy byte-identical (fail
closed). Skipped when the pinned upstream tree is absent.
"""
from __future__ import annotations
import importlib.util, os, shutil, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch
ROOT = Path(__file__).resolve().parents[2]
PINNED = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite")
PINNED_DRIVER = PINNED / "driver"
PINNED_SRC = PINNED / "tests/codeGen/should_run"
INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
INDEX = "/nix/store/pinned-c-companions/manifest.json"
PRISTINE = '        force_copy = opts.copy_files or arch("wasm32")\n'
spec = importlib.util.spec_from_file_location("ccstage150_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)


class CcStage150Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        needed = [PINNED_DRIVER / "testlib.py", PINNED_SRC / "T23034.h",
                  PINNED_SRC / "T23034.hs", PINNED_SRC / "T23034_c.c"]
        if not all(p.is_file() for p in needed):
            raise unittest.SkipTest("pinned upstream tree absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="ccstage150-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.staged = cls.tmp / "staged"; (cls.staged / "driver").mkdir(parents=True)
        for f in PINNED_DRIVER.iterdir():
            if f.is_file(): shutil.copy2(f, cls.staged / "driver" / f.name)
        cls.applied = runner.apply_checked_c_copy_gate_to_staged_driver(str(cls.staged))
        sys.path.insert(0, str(cls.staged / "driver"))
        mspec = importlib.util.spec_from_file_location("ccstage150_testlib", cls.staged / "driver/testlib.py")
        cls.m = importlib.util.module_from_spec(mspec); sys.modules["ccstage150_testlib"] = cls.m
        mspec.loader.exec_module(cls.m)
        lines = [ln.strip() for ln in (cls.staged / "driver/testlib.py").read_text(encoding="utf-8").splitlines()
                 if ln.strip().startswith("force_copy =")]
        if len(lines) != 1: raise unittest.SkipTest("no single force_copy line in gated driver")
        cls.force_line = lines[0]
        cls.srcdir = cls.tmp / "should_run"; cls.srcdir.mkdir()
        for name in ("T23034.h", "T23034.hs", "T23034_c.c"):
            shutil.copy2(PINNED_SRC / name, cls.srcdir / name)
        for name in ("Generic_c.c", "Generic.h", "Upper.C", "upper.H"):
            (cls.srcdir / name).write_text("payload %s\n" % name, encoding="utf-8")
        (cls.srcdir / "dir.c").mkdir()

    def _force(self, name, copy_files=False, wasm=False, index=True):
        ns = {"opts": SimpleNamespace(copy_files=copy_files),
              "arch": lambda a: bool(wasm and a == "wasm32"),
              "src": self.srcdir / name, "extra_file": name, "os": os}
        with patch.dict(os.environ, {INDEX_ENV: INDEX} if index else {}, clear=False):
            if not index: os.environ.pop(INDEX_ENV, None)
            exec(self.force_line, ns)
        return bool(ns["force_copy"])

    def _stage(self, name, **kw):
        run = Path(tempfile.mkdtemp(dir=str(self.tmp)))
        dst = run / name
        self.m.link_or_copy_file(str(self.srcdir / name), str(dst), self._force(name, **kw))
        return dst

    def test_regression_t23034_c_h_copied_hs_symlinked(self):
        self.assertEqual(self.applied, 1)
        suffix = getattr(self.m, "testdir_suffix", ".run")
        files = {f for f in os.listdir(str(PINNED_SRC)) if f.startswith("T23034")
                 and f != "T23034" and not f.endswith(suffix)
                 and os.path.splitext(f)[1] not in self.m.do_not_copy}
        self.assertTrue({"T23034.h", "T23034_c.c", "T23034.hs"} <= files, files)
        for name in ("T23034_c.c", "T23034.h"):
            dst = self._stage(name)
            self.assertFalse(dst.is_symlink(), name)
            self.assertEqual(dst.read_bytes(), (self.srcdir / name).read_bytes(), name)
            self.assertEqual(dst.resolve().parent, dst.parent.resolve(), name)
        self.assertTrue(self._stage("T23034.hs").is_symlink())

    def test_positive_generic_and_retained_upstream_arms(self):
        for name in ("Generic_c.c", "Generic.h"):
            self.assertTrue(self._force(name), name)
            self.assertFalse(self._stage(name).is_symlink(), name)
        self.assertTrue(self._force("T23034.hs", copy_files=True))
        self.assertTrue(self._force("T23034.hs", wasm=True))
        self.assertTrue(self._stage("T23034.hs", copy_files=True).is_file())
        self.assertFalse(self._stage("T23034.hs", copy_files=True).is_symlink())

    def test_negative_skipped_gate_and_default_staging(self):
        env = {INDEX_ENV: INDEX}
        self.assertTrue(runner.checked_c_copy_gate_applies("/stage1/ghc", env))
        for exe, e in (("", env), (None, env), ("/stage1/ghc", {}),
                       ("/stage1/ghc", {INDEX_ENV: "  "}), ("/stage1/ghc", {INDEX_ENV: None})):
            self.assertFalse(runner.checked_c_copy_gate_applies(exe, e), (exe, e))
        for name in ("T23034_c.c", "T23034.h", "T23034.hs"):
            self.assertFalse(self._force(name, index=False), name)
            self.assertTrue(self._stage(name, index=False).is_symlink(), name)
        for name in ("Upper.C", "upper.H", "dir.c"):
            self.assertFalse(self._force(name), name)

    def test_negative_anchor_drift_fails_closed(self):
        pristine_text = (PINNED_DRIVER / "testlib.py").read_text(encoding="utf-8")
        self.assertEqual(pristine_text.count(PRISTINE), 1)
        for label, text in (("drift", pristine_text.replace(PRISTINE, PRISTINE.replace('wasm32', 'wasm64'), 1)),
                            ("dup", pristine_text.replace(PRISTINE, PRISTINE + PRISTINE, 1))):
            drift = self.tmp / label; (drift / "driver").mkdir(parents=True)
            dst = drift / "driver/testlib.py"; dst.write_text(text, encoding="utf-8")
            self.assertEqual(runner.apply_checked_c_copy_gate_to_staged_driver(str(drift)), 0, label)
            self.assertEqual(dst.read_text(encoding="utf-8"), text, label)
        self.assertEqual(runner.apply_checked_c_copy_gate_to_staged_driver(str(self.tmp / "absent")), 0)
        self.assertEqual(runner.apply_checked_c_copy_gate_to_staged_driver(str(self.staged)), 0)


if __name__ == "__main__":
    unittest.main()
