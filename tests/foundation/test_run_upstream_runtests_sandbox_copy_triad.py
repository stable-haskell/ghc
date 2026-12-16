#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Sandbox-copy triad: directory inputs copied into .run, not symlinked out.

Regression: upstream do_test stages a directory extra_files entry
(e.g. a ``th/`` tree named by -working-dir in a unit file) by
mkdir + lndir, leaving symlinks .run/th/TH.hs -> staged source
outside the per-test cwd; the unified compiler refuses that root
(abs resolves outside the invocation directory).  Positive (+):
on the exe-ghc lane the staged driver replaces that one lndir
call site with a guarded copytree (symlinks=True, copy2): regular
files are copied with mtime/mode preserved, nested symlinks stay
byte-identical symlinks (their outside targets are never copied
or followed, symlink cycles cannot recurse), the checked-C gate
composes independently, and testutil.py is never rewritten.
Negative (-): a symlinked directory root is rejected via
framework_fail with nothing copied, and anchor drift/missing
driver/idempotent re-apply leave the staged copy unchanged.
Skipped when the pinned upstream tree is absent.
"""
from __future__ import annotations
import importlib.util, os, shutil, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
ROOT = Path(__file__).resolve().parents[2]
CANDIDATES = [Path(os.environ[k]) / "testsuite"
              for k in ("GHC_SRC", "GHC_PINNED_SRC") if os.environ.get(k)]
PINNED = next((p for p in CANDIDATES if (p / "driver/testlib.py").is_file()), None)
MHU = (PINNED / "tests/driver/multipleHomeUnits") if PINNED else None
PRISTINE_CALL = '            lndir(src, dst, force_copy)\n'
PRISTINE_FORCE = '        force_copy = opts.copy_files or arch("wasm32")\n'
spec = importlib.util.spec_from_file_location("sandbox_copy_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)


def _snippet(staged):
    """Dedented staged-directory block copied verbatim from testlib.py."""
    lines = (staged / "driver/testlib.py").read_text(encoding="utf-8").splitlines()
    start = next(i for i, ln in enumerate(lines) if ln == "            if src.is_symlink():")
    end = next(i for i, ln in enumerate(lines) if "os.chmod(staged_dir, 0o700)" in ln)
    if not (start < end): raise AssertionError("staged block out of order")
    return "\n".join(ln[12:] if ln.startswith(" " * 12) else ln for ln in lines[start:end + 1]) + "\n"


class SandboxCopyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if PINNED is None or not all((MHU / n).is_file() for n in ("th/TH.hs", "unitTH")):
            raise unittest.SkipTest("pinned upstream tree absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="sandbox-copy-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.staged = cls._stage("plain")
        cls.applied = runner.apply_sandbox_copy_gate_to_staged_driver(str(cls.staged))
        cls.block = _snippet(cls.staged) if cls.applied else ""
        cls.src = cls.tmp / "src"; cls.src.mkdir()
        shutil.copytree(MHU / "th", cls.src / "th")
        os.chmod(cls.src / "th", 0o755)  # pinned tree is read-only
        (cls.src / "th" / "sub").mkdir()
        (cls.src / "th" / "sub" / "Deep.hs").write_text("module Deep where\n", encoding="utf-8")
        (cls.src / "Top.hs").write_text("module Top where\n", encoding="utf-8")
        outside = cls.tmp / "outside"; (outside / "dir").mkdir(parents=True)
        (outside / "secret.hs").write_text("OUTSIDE\n", encoding="utf-8")
        (outside / "dir" / "inner.hs").write_text("OUTSIDE-DIR\n", encoding="utf-8")
        os.symlink(str(outside / "secret.hs"), str(cls.src / "th" / "linkfile.hs"))
        os.symlink(str(outside / "dir"), str(cls.src / "th" / "linkdir"))
        os.symlink(str(cls.tmp / "no-such-target"), str(cls.src / "th" / "broken.hs"))
        os.symlink(str(cls.src / "th"), str(cls.src / "th" / "cycle"))
        os.chmod(cls.src / "th" / "TH.hs", 0o640)
        os.utime(cls.src / "th" / "TH.hs", (1600000000, 1600000000))

    @classmethod
    def _stage(cls, label):
        staged = cls.tmp / label; (staged / "driver").mkdir(parents=True)
        for f in (PINNED / "driver").iterdir():
            if f.is_file() and not f.is_symlink(): shutil.copy2(f, staged / "driver" / f.name)
        return staged

    @staticmethod
    def _force_line(staged):
        lines = [ln.strip() for ln in (staged / "driver/testlib.py").read_text(encoding="utf-8").splitlines()
                 if ln.strip().startswith("force_copy =")]
        if len(lines) != 1: raise unittest.SkipTest("no single force_copy line in gated driver")
        return lines[0]

    def _exec_force(self, line, src, extra, copy_files=False, wasm=False, index=None):
        ns = {"opts": SimpleNamespace(copy_files=copy_files),
              "arch": lambda a: bool(wasm and a == "wasm32"),
              "src": Path(src), "extra_file": extra, "os": os}
        env = dict(os.environ)
        if index is None: env.pop("GHC_JVM_TEST_C_INDEX", None)
        else: env["GHC_JVM_TEST_C_INDEX"] = index
        old = os.environ.copy(); os.environ.clear(); os.environ.update(env)
        try: exec(line, ns)
        finally: os.environ.clear(); os.environ.update(old)
        return bool(ns["force_copy"])

    def _stage_dir(self, label, src=None, extra="th/"):
        run = self.tmp / label; run.mkdir()
        dst = run / "th"; dst.mkdir()  # upstream mkdir before the call site
        fails = []
        ns = {"src": Path(src or (self.src / "th")), "dst": dst, "extra_file": extra,
              "name": "t", "way": "way", "shutil": shutil, "os": os,
              "framework_fail": lambda n, w, r: fails.append(r)}
        exec(self.block, ns)
        return run, dst, fails

    def test_regression_working_dir_tree_copied_not_symlinked(self):
        self.assertEqual(self.applied, 1)
        self.assertIn("-working-dir=th", (MHU / "unitTH").read_text(encoding="utf-8"))
        # Single narrow rewrite: testutil.py pristine, one copytree block.
        self.assertEqual((self.staged / "driver/testutil.py").read_bytes(),
                         (PINNED / "driver/testutil.py").read_bytes())
        text = (self.staged / "driver/testlib.py").read_text(encoding="utf-8")
        self.assertEqual(text.count("shutil.copytree("), 1)
        self.assertNotIn(PRISTINE_CALL, text)
        run, dst, fails = self._stage_dir("run1")
        self.assertEqual(fails, [])
        staged_file = dst / "TH.hs"
        self.assertTrue(staged_file.is_file() and not staged_file.is_symlink())
        self.assertEqual(staged_file.read_bytes(), (self.src / "th" / "TH.hs").read_bytes())
        self.assertEqual(staged_file.resolve().parent, dst.resolve())
        self.assertIn(run.resolve(), staged_file.resolve().parents)
        # copy2 semantics: mtime and mode preserved, never widened/followed.
        st_src, st_dst = os.stat(self.src / "th" / "TH.hs"), os.stat(staged_file)
        self.assertEqual(int(st_dst.st_mtime), int(st_src.st_mtime))
        self.assertEqual(st_dst.st_mode & 0o777, st_src.st_mode & 0o777)

    def test_positive_nested_and_symlinks_preserved_not_followed(self):
        _, dst, fails = self._stage_dir("run2")
        self.assertEqual(fails, [])
        deep = dst / "sub" / "Deep.hs"
        self.assertTrue(deep.is_file() and not deep.is_symlink())
        self.assertEqual(deep.read_text(encoding="utf-8"), "module Deep where\n")
        # Nested legitimate symlinks preserved as symlinks, targets untouched:
        # outside content is never materialised as a copied regular file.
        for name in ("linkfile.hs", "linkdir", "broken.hs", "cycle"):
            link = dst / name
            self.assertTrue(link.is_symlink(), name)
            self.assertEqual(os.readlink(link), os.readlink(self.src / "th" / name), name)
        self.assertFalse((dst / "linkdir").is_dir() and not (dst / "linkdir").is_symlink())
        # Cycle guarded: copytree(symlinks=True) never recurses through it,
        # so staging terminates with the link itself, not an expanded tree.
        self.assertTrue((dst / "cycle").is_symlink())

    def test_positive_checked_c_and_retained_arms_compose(self):
        comp = self._stage("comp")
        self.assertEqual(runner.apply_checked_c_copy_gate_to_staged_driver(str(comp)), 1)
        self.assertEqual(runner.apply_sandbox_copy_gate_to_staged_driver(str(comp)), 1)
        self.assertEqual((comp / "driver/testutil.py").read_bytes(),
                         (PINNED / "driver/testutil.py").read_bytes())
        line = self._force_line(comp)
        for name, want in (("x.c", True), ("x.h", True), ("Top.hs", False)):
            p = self.src / name; p.write_text("x\n", encoding="utf-8")
            self.assertEqual(self._exec_force(line, p, name, index="/idx.json"), want, name)
        self.assertTrue(self._exec_force(line, self.src / "Top.hs", "Top.hs", copy_files=True))
        self.assertTrue(self._exec_force(line, self.src / "Top.hs", "Top.hs", wasm=True))
        # The composed staged block still stages a real directory.
        block = _snippet(comp)
        run = self.tmp / "run3"; run.mkdir(); dst = run / "th"; dst.mkdir()
        exec(block, {"src": self.src / "th", "dst": dst, "extra_file": "th/", "name": "t",
                     "way": "way", "shutil": shutil, "os": os,
                     "framework_fail": lambda n, w, r: self.fail(r)})
        self.assertTrue((dst / "TH.hs").is_file() and not (dst / "TH.hs").is_symlink())

    def test_positive_read_only_sources_leave_writable_test_directories(self):
        # Nix inputs are immutable. Upstream creates the directory tree
        # with mkdir and writes new artifacts beside the staged sources.
        root = self.tmp / "immutable"
        sub = root / "Lib"
        sub.mkdir(parents=True)
        (sub / "A.hs").write_text("module A where\n")
        try:
            for path in (root, sub):
                path.chmod(0o555)
            _, dst, fails = self._stage_dir("immutable-run", root)
            self.assertEqual(fails, [])
            for path in (dst, dst / "Lib"):
                self.assertEqual(path.stat().st_mode & 0o700, 0o700)
                (path / "A.hi").touch()
            self.assertEqual(sub.stat().st_mode & 0o777, 0o555)
        finally:
            for path in (root, sub, self.tmp / "immutable-run/th",
                         self.tmp / "immutable-run/th/Lib"):
                if path.exists():
                    path.chmod(0o755)

    def test_negative_root_symlink_rejected(self):
        linkdir = self.tmp / "linkroot"; os.symlink(str(self.src / "th"), str(linkdir))
        _, dst, fails = self._stage_dir("run4", src=linkdir, extra="linkroot/")
        self.assertEqual(len(fails), 1)
        self.assertIn("symlinked directory", fails[0])
        self.assertEqual(list(dst.iterdir()), [])  # nothing copied/followed

    def test_negative_fail_closed_and_idempotent(self):
        before = (self.staged / "driver/testlib.py").read_bytes()
        self.assertEqual(runner.apply_sandbox_copy_gate_to_staged_driver(str(self.staged)), 0)
        self.assertEqual((self.staged / "driver/testlib.py").read_bytes(), before)
        pristine = (PINNED / "driver/testlib.py").read_text(encoding="utf-8")
        self.assertEqual(pristine.count(PRISTINE_CALL), 1)
        for label, text in (("drift", pristine.replace(PRISTINE_CALL, PRISTINE_CALL.replace("force_copy", "False"), 1)),
                            ("dup", pristine.replace(PRISTINE_CALL, PRISTINE_CALL + PRISTINE_CALL, 1))):
            drift = self._stage(label)
            p = drift / "driver/testlib.py"; os.chmod(p, 0o644); p.write_text(text, encoding="utf-8")
            before_u = (drift / "driver/testutil.py").read_bytes()
            self.assertEqual(runner.apply_sandbox_copy_gate_to_staged_driver(str(drift)), 0, label)
            self.assertEqual(p.read_text(encoding="utf-8"), text, label)
            self.assertEqual((drift / "driver/testutil.py").read_bytes(), before_u, label)
        self.assertEqual(runner.apply_sandbox_copy_gate_to_staged_driver(str(self.tmp / "absent")), 0)


if __name__ == "__main__":
    unittest.main()
