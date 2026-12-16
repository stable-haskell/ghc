#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 oneshot86 triad: bare ``-c`` interface lookup via the
private BMSTG cache (upstream ``roles/should_fail`` Roles12 chain).

Regression: plain one-shot ``-c`` followed dependency *sources*:
step 2 (``-c Roles12a.hs``, ``import {-# SOURCE #-} Roles12``) chased
``Roles12.hs`` instead of reading step 1's published
``Roles12.hi-boot`` and reported the wrong-module error, and step 3
(``-c Roles12.hs``, ``import Roles12a``) could not read step 2's
interface without following ``Roles12a.hs``.  Stock GHC one-shot
never follows sources: it reads prior interfaces.  Approved lane:
for testsuite ``-c`` with prior interfaces the adapter preserves
``-c`` (no ``--make`` graph) and pinned GHC reads the verified
private ``.hi`` plus published ``.hi-boot`` files; explicit
``--make`` keeps the graph unchanged and the public ``ghc-ng`` ``.hi``
format is untouched.

The three steps are the raw upstream Roles12 files and Makefile
recipe verbatim (``-c`` only, no custom output dirs), run with the
private cache wire on: ``GHCJVM_TESTSUITE_BMSTG_ENABLE=1`` with a
valid root outside the working directory and a 64-hex epoch.  The
private root holds the verified ``Roles12a.hi``/``Roles12a.hi.bmstg``
(current cache wire, as in the staged Check04 lane); the published
``Roles12.hi-boot`` sits beside the sources and is retained.

Positive (+): step 2's valid boot import succeeds even when the
``Roles12.hs`` sibling is broken (its payload never appears), and
step 1 publishes a genuine retained ``.hi-boot``.  Negative (-):
corrupting the private ``.hi`` or its ``.hi.bmstg`` refuses
fail-closed (``bmstg-cache``) at step 3 with no source fallback and
no ``GHC-15843``.  Explicit ``--make`` still checks the sibling.
Step 3 on exact upstream sources reports the real ``GHC-15843``
exactly once (``Roles12.stderr``).  The staged Check04/ImpSafe03,
no-cache, no-code, custom-output, explicit-``--make`` and boot-only
lanes are exercised by their own triads and are unchanged here.
"""
from __future__ import annotations

import hashlib
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

# Raw upstream roles/should_fail files, byte for byte.
ROLES12_BOOT = (
    b"{-# LANGUAGE Haskell2010 #-}\nmodule Roles12 where\n\ndata T a\n")
ROLES12A = (
    b"{-# LANGUAGE Haskell2010 #-}\nmodule Roles12a where\n"
    b"import {-# SOURCE #-} Roles12\n")
ROLES12 = (
    b"{-# LANGUAGE Haskell2010 #-}\nmodule Roles12 where\n\n"
    b"import Roles12a\n\ndata T a\n")
BROKEN_SIBLING = (
    b'module Roles12 where\nx86 :: Int\nx86 = "boom86-broken-sibling"\n')
# Sibling for the explicit --make case: exports no Roles12.T, so the
# --make graph must refuse the boot file (boot68 precedent).
MAKE_SIBLING = b"module Roles12 where\nx86 = 1\n"
EPOCH = hashlib.sha256(b"bmstg-oneshot86-epoch").hexdigest()


class OneShot86(InstalledCompilerFixture):
    """Installed lane: bare -c reads prior interfaces, never sources."""

    def bmstg_env(self, tag):
        # Private cache root outside the per-test working directory,
        # with a valid (64-hex) epoch, per the current cache wire.
        root = self.cwd / f"bmstg86-{tag}"
        return root, {"GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
                      "GHCJVM_TESTSUITE_BMSTG_ROOT": str(root),
                      "GHCJVM_TESTSUITE_BMSTG_EPOCH": EPOCH}

    def argv(self, src, make=False):
        argv = [str(self.ghc)]
        if make:
            argv.append("--make")
        argv += ["--target=jvm", "--rts-abi=production", "--boot-jar",
                 str(self.libexec / "boot.jar"), "-c", src]
        return argv

    def launch(self, work, argv, env_extra=None):
        if self.hits.exists():
            self.hits.unlink()
        env = dict(self.child)
        env.update(env_extra or {})
        res = subprocess.run(argv, cwd=work, env=env, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def land(self, name, sibling=ROLES12):
        work = self.workdir(name)
        (work / "Roles12.hs-boot").write_bytes(ROLES12_BOOT)
        (work / "Roles12a.hs").write_bytes(ROLES12A)
        (work / "Roles12.hs").write_bytes(sibling)
        return work

    def published_boot(self, work):
        dest = work / "Roles12.hi-boot"
        self.assertTrue(dest.is_file(), "no published Roles12.hi-boot")
        body = dest.read_bytes()
        self.assertTrue(body)
        self.assertNotEqual(body, ROLES12_BOOT)
        self.assertIn(b"Roles12", body)
        return body

    def private_file(self, root, name):
        hits = sorted(root.rglob(name)) if root.exists() else []
        self.assertEqual(len(hits), 1, (name, hits))
        return hits[0]

    def assert_only_dependency_archive(self, work):
        self.assertEqual(list(work.rglob("*.o")), [])
        # Bare -c publishes the requested root archive. No .jar may
        # appear for the imported implementation, even on errors.
        archive = work / "Roles12a.jar"
        self.assertEqual(list(work.rglob("*.jar")), [archive])
        with zipfile.ZipFile(archive) as jar:
            self.assertIsNone(jar.testzip())
            self.assertTrue(jar.namelist())
        # Interfaces live in the private cache, never beside sources;
        # the only published interface is Roles12.hi-boot.
        self.assertEqual(list(work.glob("*.hi")), [])

    def step1(self, work, env):
        res = self.launch(work, self.argv("Roles12.hs-boot"), env)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return res, self.published_boot(work)

    def step2(self, work, env, root):
        res = self.launch(work, self.argv("Roles12a.hs"), env)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.private_file(root, "Roles12a.hi")
        self.private_file(root, "Roles12a.hi.bmstg")
        self.assert_only_dependency_archive(work)
        return res

    def steps12(self, name, sibling=ROLES12, boot_env=True):
        root, env = self.bmstg_env(name)
        work = self.land(f"oneshot86-{name}", sibling)
        # Shot90 regression shape: the real adapter admits no BMSTG
        # env for the bare .hs-boot step 1, so its .hi-boot is
        # published in cwd only and no bcHiDir copy exists; steps 2-3
        # run cached.  The self-boot lookup at step 3 must still find
        # the published cwd .hi-boot, staged into the scratch finder
        # tree (fresh finder cache; cwd otherwise never searched).
        _, boot = self.step1(work, env if boot_env else {})
        return work, root, env, boot, self.step2(work, env, root)

    def test_regression_roles12_three_step_15843_exactly_once(self):
        # Makefile chain on exact upstream files: step 1 publishes
        # Roles12.hi-boot beside the source, step 2 imports it via
        # SOURCE without following Roles12.hs, step 3 imports the
        # verified private Roles12a.hi and pinned GHC reports the
        # real GHC-15843 exactly once (Roles12.stderr golden).
        work, _, env, boot, _ = self.steps12("chain")
        res = self.launch(work, self.argv("Roles12.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertEqual(out.count(b"GHC-15843"), 1, out[-2000:])
        self.assertIn(b"Roles12.hs:6:1: error: [GHC-15843]", out)
        self.assertIn(b"conflicting definitions", out)
        self.assertIn(b"The roles do not match.", out)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)
        self.assert_only_dependency_archive(work)

    def test_positive_boot_import_ignores_broken_sibling(self):
        # Step 2 must read the published .hi-boot only: with
        # Roles12.hs broken, stock one-shot still succeeds and the
        # sibling payload never reaches a diagnostic.
        work, _, _, boot, res2 = self.steps12("broken", BROKEN_SIBLING)
        self.assertNotIn(b"boom86", res2.stdout + res2.stderr)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)
        self.assert_only_dependency_archive(work)

    def _corrupt_refuses(self, name, suffix):
        work, root, env, boot, _ = self.steps12(name)
        cache = self.private_file(root, f"Roles12a{suffix}")
        damaged = bytearray(cache.read_bytes())
        self.assertTrue(damaged)
        damaged[-1] ^= 0xFF
        cache.write_bytes(bytes(damaged))
        res = self.launch(work, self.argv("Roles12.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        # Fail closed on the unverified private interface: never
        # silently fall back to following Roles12a.hs (which would
        # report GHC-15843 instead of refusing).
        self.assertIn(b"bmstg-cache", out)
        self.assertNotIn(b"GHC-15843", out)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)
        self.assert_only_dependency_archive(work)

    def test_negative_corrupt_private_hi_refuses_closed(self):
        self._corrupt_refuses("corrupthi", ".hi")

    def test_negative_corrupt_private_bmstg_refuses_closed(self):
        self._corrupt_refuses("corruptbmstg", ".hi.bmstg")

    def test_regression_cwd_hi_boot_selfboot_after_uncached_step1(self):
        # Step 1 uncached (cwd .hi-boot only), steps 2-3 cached:
        # step 3's self-boot check must read the cwd .hi-boot and
        # report GHC-15843 exactly once, as in Roles12.stderr.
        work, root, env, boot, _ = self.steps12("cwdselboot", boot_env=False)
        self.assertEqual(list(root.rglob("Roles12.hi-boot")), [])
        res = self.launch(work, self.argv("Roles12.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertEqual(out.count(b"GHC-15843"), 1, out[-2000:])
        self.assertIn(b"Roles12.hs:6:1: error: [GHC-15843]", out)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)
        self.assert_only_dependency_archive(work)

    def test_negative_corrupt_private_hi_refuses_after_uncached_step1(self):
        # Same uncached-step1 chain: a corrupt private Roles12a.hi
        # still refuses fail-closed at verification, before any
        # self-boot check -- never GHC-15843, never source fallback.
        work, root, env, boot, _ = self.steps12("cwdcorrupt", boot_env=False)
        cache = self.private_file(root, "Roles12a.hi")
        damaged = bytearray(cache.read_bytes())
        damaged[-1] ^= 0xFF
        cache.write_bytes(bytes(damaged))
        res = self.launch(work, self.argv("Roles12.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertIn(b"bmstg-cache", out)
        self.assertNotIn(b"GHC-15843", out)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)

    def test_negative_missing_private_hi_refuses_despite_cwd_hi(self):
        # Regression (fc94): with the private Roles12a.hi removed, an
        # injected cwd Roles12a.hi (genuine bytes) must never be read:
        # verification refuses fail-closed before any finder fallback.
        work, root, env, boot, _ = self.steps12("cwdhi")
        cache = self.private_file(root, "Roles12a.hi")
        injected = cache.read_bytes()
        cache.unlink()
        self.private_file(root, "Roles12a.hi.bmstg").unlink()
        (work / "Roles12a.hi").write_bytes(injected)
        res = self.launch(work, self.argv("Roles12.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertIn(b"bmstg-cache", out)
        self.assertIn(b"no verified private .hi", out)
        self.assertNotIn(b"GHC-15843", out)
        self.assertEqual((work / "Roles12.hi-boot").read_bytes(), boot)
        self.assertEqual(list(work.rglob("*.jar")),
                         [work / "Roles12a.jar"])

    # Transitive chain: Top -> B -> A, plus a Boot.hi-boot sibling so
    # every bare -c step is in the boot-sibling lane.
    CHAIN_A = b"module A where\naVal :: Int\naVal = 1\n"
    CHAIN_B = (b"module B where\nimport A\nbVal :: Int\nbVal = aVal\n")
    CHAIN_TOP = b"module Top where\nimport B\ntopVal :: Int\ntopVal = bVal\n"
    CHAIN_BOOT = b"module Boot where\n\ndata T a\n"

    def land_chain(self, name):
        work = self.workdir(name)
        (work / "Boot.hs-boot").write_bytes(self.CHAIN_BOOT)
        (work / "A.hs").write_bytes(self.CHAIN_A)
        (work / "B.hs").write_bytes(self.CHAIN_B)
        (work / "Top.hs").write_bytes(self.CHAIN_TOP)
        return work

    def steps_chain_ab(self, name):
        root, env = self.bmstg_env(name)
        work = self.land_chain(f"oneshot86-{name}")
        res = self.launch(work, self.argv("Boot.hs-boot"), env)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        for src in ("A.hs", "B.hs"):
            res = self.launch(work, self.argv(src), env)
            self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return work, root, env

    def test_positive_transitive_private_hi_staged_for_root(self):
        # Top imports only B; A reaches the finder solely through
        # B's verified summary (transitive staging), never cwd.
        work, root, env = self.steps_chain_ab("chainpos")
        res = self.launch(work, self.argv("Top.hs"), env)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        # Regression: lowering B used to refuse "unknown callee aVal".
        # Verify that each archive contains precisely its home closure.
        for stem, modules in (("A", {"A"}), ("B", {"B", "A"}),
                              ("Top", {"Top", "B", "A"})):
            with zipfile.ZipFile(work / f"{stem}.jar") as jar:
                self.assertIsNone(jar.testzip())
                self.assertEqual({n for n in jar.namelist()
                                  if n.startswith("hs/main/") and n.endswith(".link.json")},
                                 {f"hs/main/{m}.link.json" for m in modules})
        self.assertEqual(list(work.glob("*.hi")), [])

    def test_negative_transitive_missing_private_hi_refuses(self):
        # A's private .hi removed (injected cwd copy present): the
        # walk Top -> B -> A must refuse, not fall back to cwd A.hi.
        work, root, env = self.steps_chain_ab("chainneg")
        cache = self.private_file(root, "A.hi")
        injected = cache.read_bytes()
        cache.unlink()
        self.private_file(root, "A.hi.bmstg").unlink()
        (work / "A.hi").write_bytes(injected)
        res = self.launch(work, self.argv("Top.hs"), env)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertIn(b"bmstg-cache", out)
        self.assertIn(b"no verified private .hi", out)

    def test_positive_explicit_make_still_checks_sibling(self):
        # Explicit --make keeps the graph lane: the sibling is
        # processed (pinned GHC-91999 for the missing Roles12.T),
        # unlike bare -c which ignores it. No private cache env.
        work = self.land("oneshot86-make", MAKE_SIBLING)
        res = self.launch(work, self.argv("Roles12.hs-boot", make=True))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        out = res.stdout + res.stderr
        self.assertIn(b"GHC-91999", out)
        self.assertIn(b"Roles12.T", out)
        self.assertEqual(list(work.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
