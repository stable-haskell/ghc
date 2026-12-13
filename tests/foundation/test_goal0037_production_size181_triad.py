#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
from __future__ import annotations
import importlib.util, os, shlex, shutil, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch
ROOT = Path(__file__).resolve().parents[2]
PINNED_DRIVER = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite/driver")
spec = importlib.util.spec_from_file_location("size181_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)

def _exe(path, body):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(body if isinstance(body, bytes) else body.encode()); path.chmod(0o755)
    return str(path)

class TargetSize181Triad(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pkg180-"))
        self.addCleanup(shutil.rmtree, self.tmp, ignore_errors=True)
    def _load(self, tag, staged):
        self.addCleanup(sys.path.remove, str(staged / "driver"))
        self.addCleanup(sys.modules.pop, tag, None)
        sys.path.insert(0, str(staged / "driver"))
        mspec = importlib.util.spec_from_file_location(tag, staged / "driver/testlib.py")
        mod = importlib.util.module_from_spec(mspec); sys.modules[tag] = mod; mspec.loader.exec_module(mod); return mod
    def _size(self):
        if not (PINNED_DRIVER / "testlib.py").is_file(): self.skipTest("pinned upstream driver unavailable")
        base = self.tmp / "size"; pristine, gated = base / "pristine", base / "gated"
        for staged in (pristine, gated):
            (staged / "driver").mkdir(parents=True)
            for f in PINNED_DRIVER.iterdir():
                if f.is_file(): shutil.copy2(f, staged / "driver" / f.name)
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(str(gated)), 1)
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(str(gated)), 1)
        gmod, pmod = self._load("pkg180_gated_testlib", gated), self._load("pkg180_pristine_testlib", pristine)
        legit = self.tmp / "legit"; legit.mkdir(); (legit / "a").write_bytes(b"12345"); (legit / "b").write_bytes(b"1234567")
        libdir = self.tmp / "frontend-lib"; (libdir / "sub").mkdir(parents=True)
        (libdir / "host.a").write_bytes(b"H" * 100); (libdir / "sub" / "x").write_bytes(b"S" * 3)
        cwd = self.tmp / "cwd"; cwd.mkdir(); (cwd / "junk").write_bytes(b"J" * 999); marker = self.tmp / "ghc-pkg-invoked"
        sentinel = _exe(self.tmp / "sentinel/ghc-pkg", "#!/bin/sh\necho x >> %s\nprintf 'library-dirs: %%s\\n' %s\n" % (shlex.quote(str(marker)), shlex.quote(str(legit))))
        for mod in (gmod, pmod):
            self.enterContext(patch.object(mod.config, "libdir", str(libdir), create=True))
            self.enterContext(patch.object(mod.config, "ghc_pkg", sentinel, create=True))
        return SimpleNamespace(g=gmod, p=pmod, legit=legit, libdir=libdir, cwd=cwd, marker=marker)
    def _current(self, collector):
        opts = SimpleNamespace(generic_stats_test={}); collector("array_dir", opts)
        return opts.generic_stats_test["size"]["current"]("normal")
    def test_regression_array_dir_refuses_before_host_lookup(self):
        s = self._size(); s.marker.unlink(missing_ok=True); old = os.getcwd(); os.chdir(s.cwd); self.addCleanup(os.chdir, old)
        with self.assertRaises(s.g.StatsException): self._current(s.g.collect_size_ghc_pkg(100, "array"))
        with self.assertRaises(s.g.StatsException): self._current(s.g.collect_object_size(100, "array"))
        self.assertFalse(s.marker.exists())
    def test_positive_legit_dir_and_pristine_native_preserved(self):
        s = self._size()
        self.assertEqual(self._current(s.g.collect_size_dir(10, s.legit)), 12)
        self.assertEqual(self._current(s.p.collect_size_dir(10, s.libdir)), 103)
        s.marker.unlink(missing_ok=True)
        self.assertEqual(self._current(s.p.collect_size_ghc_pkg(100, "array")), 12); self.assertTrue(s.marker.exists())
    def test_negative_libdir_empty_and_drift_fail_closed(self):
        s = self._size()
        for path in (s.libdir, s.libdir / "sub", None, ""):
            with self.assertRaises(s.g.StatsException, msg=repr(path)): self._current(s.g.collect_size_dir(10, path))
        self.assertTrue(runner.target_size_gate_applies("/stage/ghc", "temurin-jar"))
        for exe, target in (("", "temurin-jar"), (None, "temurin-jar"), ("/stage/ghc", ""), ("/stage/ghc", "temurin-ncg")):
            self.assertFalse(runner.target_size_gate_applies(exe, target), (exe, target))
        text = (PINNED_DRIVER / "testlib.py").read_text(encoding="utf-8")
        self.assertEqual(text.count(runner._TARGET_SIZE_PKG_PRISTINE_ANCHOR), 1)
        drift = self.tmp / "drift"; (drift / "driver").mkdir(parents=True); bad = text.replace("library-dirs", "library-dir", 1)
        dst = drift / "driver/testlib.py"; dst.write_text(bad, encoding="utf-8")
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(str(drift)), 0); self.assertEqual(dst.read_text(encoding="utf-8"), bad)
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(str(self.tmp / "absent")), 0)

    def test_staged_symlink_is_replaced_and_partial_guard_refused(self):
        self._size()
        root = self.tmp / "linked"
        (root / "driver").mkdir(parents=True)
        src = self.tmp / "size/pristine/driver/testlib.py"
        dst = root / "driver/testlib.py"
        saved = src.read_bytes()
        dst.symlink_to(src)
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(root), 1)
        self.assertFalse(dst.is_symlink())
        self.assertEqual(src.read_bytes(), saved)
        dst.write_text("# _refuse_unobservable_target_size\n" + src.read_text())
        self.assertEqual(runner.apply_target_size_gate_to_staged_driver(root), 0)

if __name__ == "__main__":
    unittest.main()
