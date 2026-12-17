#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ``spliceGraph`` import-graph hang.

Regression: upstream ``splice-imports:T26087`` (cyclic graph via a TH
consumer) timed out before reachability was gated on pinned SCCs, so
cyclic graphs are diagnosed by pinned GHC, and ``SOURCE`` graphs stay
acyclic. Plain roots (``Module.hs``, no ``./``), accepted diag flags,
timeouts, macOS only via ``sandbox-exec -f $GHC_JVM_TEST_COMPILER_PROFILE``.

Env (in ``setUpClass``; skip only when all absent):
``G37_INSTALLED_GHC``/``G37_BOOT_JAR`` pair, ``GHC_SRC`` mandatory with
it, profile on macOS, ``JAVA_HOME`` inherited.

Regression byte-equals the ``T26087.stderr`` golden.

Positives (+): pass ``-hidir hi`` (positives only) and assert a
nonempty ``hi/<Module>.hi`` for the root and each dependency, plus
real ``PK``/``CAFEBABE`` jars. Interfaces are emitted only when a
``-hidir`` is given (``GhcdMain.publishProductionNoLink``), so a plain
``-c`` success carries jars but no ``.hi``.

Negative (-): TH singleton self-import in stock self-cycle form.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

TIMEOUT = 180

DIAG = (
    "-v0",
    "-fno-diagnostics-show-caret",
    "-fdiagnostics-color=never",
    "-fprint-error-index-links=never",
)

PROVIDER = "module SpliceProvider where\nanswer :: Int\nanswer = 41\n"
CONSUMER = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module SpliceConsumer where\n"
    "import SpliceProvider (answer)\n"
    "value :: Int\n"
    "value = answer\n"
    "marker :: Int\n"
    "marker = $([| 7 |])\n"
)
BOOT_A = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module BootA where\n"
    "import {-# SOURCE #-} BootB\n"
    "aVal :: Int\n"
    "aVal = bVal\n"
)
BOOT_B = "module BootB where\nimport BootA\nbVal :: Int\nbVal = aVal\n"
BOOT_B_BOOT = "module BootB where\nbVal :: Int\n"
LONELY = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module Lonely where\n"
    "import Lonely\n"
    "x :: Int\n"
    "x = 1\n"
)


def _require(condition, message):
    if not condition:
        raise AssertionError(message)


class SpliceGraphInstalledTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc_env, boot_env, src_env = (
            os.environ.get(name, "").strip()
            for name in ("G37_INSTALLED_GHC", "G37_BOOT_JAR", "GHC_SRC")
        )

        if not ghc_env and not boot_env and not src_env:
            raise unittest.SkipTest("needs installed GHC_SRC/G37 env")

        if bool(ghc_env) != bool(boot_env):
            raise unittest.SkipTest("G37 pair binds or skips together")

        if not ghc_env:
            raise unittest.SkipTest("needs G37_INSTALLED_GHC/G37_BOOT_JAR")

        _require(src_env, "GHC_SRC mandatory on installed invocation")

        cls.ghc = Path(ghc_env)
        cls.boot = Path(boot_env)
        cls.upstream = Path(src_env) / "testsuite/tests/splice-imports"

        _require(
            cls.ghc.is_absolute() and cls.ghc.is_file() and os.access(cls.ghc, os.X_OK),
            f"installed ghc: {ghc_env}",
        )
        _require(
            cls.boot.is_absolute() and cls.boot.is_file(),
            f"boot: {boot_env}",
        )

        for name in ("T26087A.hs", "T26087B.hs", "T26087.stderr"):
            _require((cls.upstream / name).is_file(), f"upstream {name}")

        cls.profile = os.environ.get(
            "GHC_JVM_TEST_COMPILER_PROFILE", ""
        ).strip()

        if sys.platform == "darwin":
            _require(Path(cls.profile).is_file(), "profile required (macOS)")
            _require(Path("/usr/bin/sandbox-exec").is_file(), "sandbox-exec")

    def setUp(self):
        self._tmpdir = tempfile.TemporaryDirectory(prefix="splicegraph-")
        self.addCleanup(self._tmpdir.cleanup)
        self.root = Path(self._tmpdir.name).resolve()

    def land(self, name):
        path = self.root / name
        path.mkdir(parents=True)
        return path

    def compile_root(self, land, filename, *, with_hidir=False):
        argv = [
            str(self.ghc),
            "--make",
            "--target=jvm",
            "--rts-abi=production",
            "--boot-jar",
            str(self.boot),
            "-c",
            filename,
            "-O0",
            *DIAG,
        ]

        if with_hidir:
            argv.extend(("-hidir", "hi"))

        if sys.platform == "darwin":
            argv = ["/usr/bin/sandbox-exec", "-f", self.profile, *argv]

        return subprocess.run(
            argv,
            cwd=str(land),
            env=dict(os.environ),
            capture_output=True,
            timeout=TIMEOUT,
        )

    def write(self, land, name, text):
        (land / name).write_text(text, encoding="utf-8")

    def classes_of(self, jar):
        _require(jar.read_bytes()[:4] == b"PK\x03\x04", jar.name)

        found = set()

        with zipfile.ZipFile(jar) as archive:
            _require(archive.testzip() is None, jar.name)

            for name in archive.namelist():
                if name.endswith(".class"):
                    _require(
                        archive.read(name).startswith(b"\xca\xfe\xba\xbe"),
                        name,
                    )
                    found.add(Path(name).name[:-6].split("$", 1)[0])

        return found

    def assert_hi(self, land, module):
        interface = land / "hi" / f"{module}.hi"

        self.assertTrue(interface.is_file(), f"no {module}.hi under hi/")
        self.assertGreater(
            interface.stat().st_size, 0, f"empty {module}.hi under hi/"
        )

    def assert_real_module(self, land, module):
        self.assert_hi(land, module)

        jars = sorted(land.rglob(module + ".jar"))
        self.assertTrue(jars, f"no {module}.jar")

        for jar in jars:
            self.assertIn(module, self.classes_of(jar), jar.name)

        return jars

    def assert_silent_failure(self, proc, land):
        self.assertNotEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(proc.stdout, b"")
        self.assertNotIn(b"Uncaught exception", proc.stderr)
        self.assertNotIn(b"HasCallStack", proc.stderr)

        for pattern in ("*.jar", "*.hi", "*.o", "*.o-boot", "*.hi-boot"):
            self.assertEqual(sorted(land.rglob(pattern)), [], pattern)

    def test_regression_t26087_exact_upstream_golden(self):
        land = self.land("t26087")

        for name in ("T26087A.hs", "T26087B.hs"):
            (land / name).write_bytes((self.upstream / name).read_bytes())

        proc = self.compile_root(land, "T26087A.hs")

        self.assert_silent_failure(proc, land)
        self.assertEqual(
            proc.stderr, (self.upstream / "T26087.stderr").read_bytes()
        )

    def test_positive_th_prelude_quote_real_bytecode(self):
        self.assertNotIn("Language.Haskell.TH", CONSUMER)

        land = self.land("thcase")
        self.write(land, "SpliceProvider.hs", PROVIDER)
        self.write(land, "SpliceConsumer.hs", CONSUMER)

        proc = self.compile_root(land, "SpliceConsumer.hs", with_hidir=True)

        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual((proc.stdout, proc.stderr), (b"", b""))

        self.assert_real_module(land, "SpliceConsumer")
        self.assert_hi(land, "SpliceProvider")

        union = set()

        for jar in sorted(land.rglob("*.jar")):
            union |= self.classes_of(jar)

        self.assertTrue({"SpliceConsumer", "SpliceProvider"} <= union)
        self.assertFalse(any("NonPortable" in name for name in union))

    def test_positive_source_boot_cycle_real_bytecode(self):
        land = self.land("bootcase")
        self.write(land, "BootA.hs", BOOT_A)
        self.write(land, "BootB.hs", BOOT_B)
        self.write(land, "BootB.hs-boot", BOOT_B_BOOT)

        proc = self.compile_root(land, "BootA.hs", with_hidir=True)

        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual((proc.stdout, proc.stderr), (b"", b""))

        jars = self.assert_real_module(land, "BootA")
        self.assert_hi(land, "BootB")
        self.assertIn("BootB", self.classes_of(jars[0]))

    def test_negative_self_import_singleton_fails_closed(self):
        land = self.land("selfcase")
        self.write(land, "Lonely.hs", LONELY)

        proc = self.compile_root(land, "Lonely.hs")

        self.assert_silent_failure(proc, land)

        err = proc.stderr.decode("utf-8", "replace")
        self.assertIn("Lonely.hs: error: [GHC-92213]", err)
        self.assertIn("module ‘main:Lonely’ (Lonely.hs) imports itself", err)


if __name__ == "__main__":
    unittest.main()
