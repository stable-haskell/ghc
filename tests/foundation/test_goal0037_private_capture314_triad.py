#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deferred boot-index validation on the fresh private lane (T8431).

Regression: the T8431 parse-error shape (``)``) on the
testsuite-private compile-only lane -- single .hs root, no
explicit output, adapter BMSTG env with an owned 0700 root and
an absent namespace -- must surface the pinned frontend
diagnostic immediately, without the expensive upfront boot-index
validation and without any publication. Before the fix the boot
refusal won and the parse diagnostic never appeared.

Positive (+): a valid source on the same lane captures into a
brand-new private staging directory, then validates the full
boot index (boot-index timing bracket after capture, before
lowering), publishes its jar, renames the staging directory
into the still-absent final namespace, and seals the reusable
private BMSTG cache there.

Negative (-): a corrupt boot jar with a valid source still
refuses after capture, with no jar, no final namespace and no
staging residue (only the staging directory is removed; no
real namespace is ever deleted); with an explicit -o output the
corrupted boot wins before capture; a merely ambient env triple
whose root is not adapter-owned (mode 0755) also keeps the
archive-first order; an already-existing nonempty private
namespace is kept byte-for-byte intact under the archive-first
order; and bogus controls (a non-hex epoch, a root that is a
regular file) likewise keep the archive-first order. Boot
refusals are asserted with their exact
``ghc: refusing: --boot-jar: <path>: `` diagnostic prefix.
"""
from __future__ import annotations
import hashlib
import re
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402,F401

GOOD = b"module Good where\nvalue :: Int\nvalue = 42\n"
BAD = b")\n"
EPOCH = hashlib.sha256(b"private-capture314-epoch").hexdigest()
PHASE_RE = re.compile(rb"event=(start|end) phase=([a-z][a-z-]*)")


class PrivateCapture314(InstalledCompilerFixture):
    def bmstg_env(self, tag, root_mode=0o700):
        root = self.cwd / f"bmstg-{tag}"
        root.mkdir(mode=root_mode, exist_ok=True)
        root.chmod(root_mode)
        env = {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
               "GHCJVM_TESTSUITE_BMSTG_ROOT": str(root),
               "GHCJVM_TESTSUITE_BMSTG_EPOCH": EPOCH,
               "GHC_JVM_ARCHIVE_TIMING": "1"}
        return root, env

    def launch(self, work, argv, env_extra):
        if self.hits.exists():
            self.hits.unlink()
        env = dict(self.child)
        env.update(env_extra)
        res = subprocess.run(argv, cwd=work, env=env, timeout=600,
                             capture_output=True)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked")
        return res

    def compile_c(self, work, boot, src, env_extra, extra=()):
        argv = [str(self.ghc), "--make", "-c", "--target=jvm",
                "--rts-abi=production", "--boot-jar", str(boot)]
        return self.launch(work, argv + list(extra) + [src], env_extra)

    def junk_boot(self):
        junk = self.cwd / "junkboot"
        junk.write_bytes(b"not a jar" * 64)
        return junk

    @staticmethod
    def phases(stderr):
        return [(m.group(2).decode(), m.group(1).decode())
                for m in PHASE_RE.finditer(stderr)]

    def assert_no_publication(self, work):
        for pat in ("*.jar", "*.hi", "*.o", "*.hi.bmstg"):
            self.assertEqual(list(work.glob(pat)), [], pat)

    def assert_no_cache_files(self, root):
        for pat in ("*.bmstg", "*.hi", "*.o"):
            self.assertEqual(list(root.rglob(pat)), [], pat)

    def assert_no_staging(self, root):
        self.assertEqual(
            [p for p in root.rglob("*") if p.name.startswith("bmstg-staging-")],
            [], "staging residue survives")

    def assert_boot_refusal_exact(self, res, boot):
        # The exact archive diagnostic, up to the archive
        # reader's own error text after the final colon.
        self.assertIn(b"ghc: refusing: --boot-jar: "
                      + str(boot).encode() + b": ", res.stderr)

    @staticmethod
    def snapshot(root):
        return {str(p.relative_to(root)): p.read_bytes()
                for p in sorted(root.rglob("*")) if p.is_file()}

    def trio(self, tag):
        work = self.workdir(tag)
        (work / "Good.hs").write_bytes(GOOD)
        (work / "Bad.hs").write_bytes(BAD)
        return work

    def test_regression_parse_diagnostic_before_boot_validation(self):
        # T8431 shape: malformed source, corrupt boot, fresh
        # private lane. The parse diagnostic wins; the boot index
        # is never read (no boot-index phase) and nothing is
        # published or sealed.
        root, env = self.bmstg_env("regression")
        work = self.trio("private314-regression")
        res = self.compile_c(work, self.junk_boot(), "Bad.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assertIn(b"parse error", res.stderr)
        self.assertNotIn(b"refusing: --boot-jar", res.stderr)
        phases = self.phases(res.stderr)
        self.assertIn(("capture", "end"), phases)
        self.assertNotIn("boot-index", [p for p, _e in phases])
        self.assert_no_publication(work)
        self.assert_no_cache_files(root)
        self.assert_no_staging(root)
        self.assertEqual([p for p in root.rglob("*") if p.is_file()], [])

    def test_negative_corrupt_boot_valid_source_refuses_no_publication(self):
        # Valid source captures into staging on the deferred
        # lane, then the full boot validation refuses: no jar,
        # no final namespace is ever created, and the bracket
        # removes only the staging directory.
        root, env = self.bmstg_env("corruptvalid")
        work = self.trio("private314-corruptvalid")
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Good.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        phases = self.phases(res.stderr)
        self.assertLess(phases.index(("capture", "end")),
                        phases.index(("boot-index", "start")))
        self.assertIn(("boot-index", "end"), phases)
        self.assert_no_publication(work)
        self.assert_no_staging(root)
        self.assertEqual([p for p in root.rglob("*") if p.is_file()], [])

    def test_negative_explicit_output_corrupt_boot_wins(self):
        # With -o the lane is not deferred: the corrupted boot
        # refuses before capture, so no parse diagnostic appears.
        _root, env = self.bmstg_env("explicit")
        work = self.trio("private314-explicit")
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Bad.hs", env,
                             extra=("-o", "Out.jar"))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        self.assertNotIn(b"parse error", res.stderr)
        phases = self.phases(res.stderr)
        self.assertIn(("boot-index", "end"), phases)
        self.assertNotIn("capture", [p for p, _e in phases])
        self.assertFalse((work / "Out.jar").exists())

    def test_negative_ambient_root_not_adapter_owned_boot_wins(self):
        # Mere env presence is not the guard: a 0755 root is not
        # the adapter-owned private root, so the archive-first
        # order (and its boot refusal) is kept.
        _root, env = self.bmstg_env("ambient", root_mode=0o755)
        work = self.trio("private314-ambient")
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Bad.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        self.assertNotIn(b"parse error", res.stderr)
        self.assert_no_publication(work)

    def test_negative_existing_nonempty_namespace_kept_intact(self):
        # A populated private namespace is never deleted or
        # deferred on: the second run in the same directory and
        # env keeps the archive-first order (corrupt boot wins
        # before capture) and every pre-existing cache file is
        # kept byte-for-byte intact.
        root, env = self.bmstg_env("existing")
        work = self.trio("private314-existing")
        first = self.compile_c(work, self.libexec / "boot.jar",
                               "Good.hs", env)
        self.assertEqual(first.returncode, 0, first.stderr[-1200:])
        jar = work / "Good.jar"
        self.assertTrue(zipfile.is_zipfile(jar))
        jar.unlink()
        before = self.snapshot(root)
        self.assertTrue(before, "no sealed cache to keep intact")
        self.assertTrue(any(n.endswith(".bmstg") for n in before))
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Bad.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        self.assertNotIn(b"parse error", res.stderr)
        phases = self.phases(res.stderr)
        self.assertIn(("boot-index", "end"), phases)
        self.assertNotIn("capture", [p for p, _e in phases])
        self.assert_no_publication(work)
        self.assert_no_staging(root)
        self.assertEqual(self.snapshot(root), before)

    def test_negative_bogus_epoch_keeps_archive_first(self):
        # Bogus control: a non-hex epoch never resolves a private
        # namespace, so the archive-first order is kept.
        _root, env = self.bmstg_env("bogusepoch")
        env["GHCJVM_TESTSUITE_BMSTG_EPOCH"] = "bogus-not-hex"
        work = self.trio("private314-bogusepoch")
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Bad.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        self.assertNotIn(b"parse error", res.stderr)
        self.assert_no_publication(work)

    def test_negative_root_is_file_keeps_archive_first(self):
        # Bogus control: a root that is a regular file is not the
        # adapter-owned private directory, so the archive-first
        # order is kept and the file is untouched.
        rootfile = self.cwd / "bmstg-rootfile"
        rootfile.write_bytes(b"not a directory")
        env = {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
               "GHCJVM_TESTSUITE_BMSTG_ROOT": str(rootfile),
               "GHCJVM_TESTSUITE_BMSTG_EPOCH": EPOCH,
               "GHC_JVM_ARCHIVE_TIMING": "1"}
        work = self.trio("private314-rootfile")
        boot = self.junk_boot()
        res = self.compile_c(work, boot, "Bad.hs", env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1200:])
        self.assert_boot_refusal_exact(res, boot)
        self.assertNotIn(b"parse error", res.stderr)
        self.assert_no_publication(work)
        self.assertEqual(rootfile.read_bytes(), b"not a directory")

    def test_positive_valid_private_lane_full_validation_and_cache(self):
        root, env = self.bmstg_env("valid")
        work = self.trio("private314-valid")
        res = self.compile_c(work, self.libexec / "boot.jar", "Good.hs", env)
        self.assertEqual(res.returncode, 0, res.stderr[-1200:])
        jar = work / "Good.jar"
        self.assertTrue(zipfile.is_zipfile(jar))
        phases = self.phases(res.stderr)
        self.assertLess(phases.index(("capture", "end")),
                        phases.index(("boot-index", "start")))
        self.assertIn(("boot-index", "end"), phases)
        self.assertIn(("plans", "start"), phases)
        sealed = list(root.rglob("*.bmstg"))
        self.assertTrue(sealed,
                        "sealed BMSTG cache missing after validated success")
        # Published by rename into the final namespace: a direct
        # 64-hex child of the root, with no staging residue.
        finals = {p.parent.parent for p in sealed}
        self.assertTrue(finals)
        for fin in finals:
            self.assertEqual(fin.parent, root)
            self.assertEqual(len(fin.name), 64)
            self.assertTrue(all(c in "0123456789abcdef" for c in fin.name))
        self.assert_no_staging(root)
        for pat in ("*.hi", "*.o", "*.hi.bmstg"):
            self.assertEqual(list(work.glob(pat)), [], pat)


if __name__ == "__main__":
    unittest.main()
