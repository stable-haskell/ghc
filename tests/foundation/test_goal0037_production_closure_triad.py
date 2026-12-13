#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 closure40: production ABI + boot companion for the closure jar.

Regression: plain exe_closure_argv keeps boot docs as inputs, gains
--rts-abi=production on the existing --boot-archive door.
Positive (+): GHC_JVM_PRODUCTION_BOOT_JAR companion rides --boot-jar
only (boot docs leave inputs, jar never positional), fingerprint
binds exe + production ABI + companion SHA.
Negative (-): missing/empty/corrupt/Panic-less companion and
companion-as-input refuse fail-closed (ValueError) before invocation.
Behavioural only: argv/fingerprint/resolver public APIs, no compiles.
"""
from __future__ import annotations
import tempfile, unittest, zipfile
from pathlib import Path
import sys
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

PANIC = "GHC.Internal.Prim.Panic"
BASE = "GHC.Internal.Base"

def fake_boot_jar(path: Path, modules=(PANIC, BASE), extra=b"one") -> Path:
    with zipfile.ZipFile(path, "w") as zf:
        for mod in modules:
            stem = "hs/ghc-internal/" + mod.replace(".", "/")
            zf.writestr(stem + ".class", b"\xca\xfe\xba\xbe" + extra)
            zf.writestr(stem + ".link.json", b"{}")
    return path

class Closure40ProductionBootTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="closure40-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.exe = self.dir / "ghc"; self.exe.write_bytes(b"fake-exe")
        self.boot_doc = self.dir / "GHC.Internal.Base.jstg.json"
        self.boot_doc.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.closure_doc = self.dir / "Data.Extra.jstg.json"
        self.closure_doc.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.th_doc = self.dir / "GHC.Internal.TH.Syntax.jstg.json"
        self.th_doc.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.out = self.dir / "closure-archive.jar"
        self.companion = fake_boot_jar(self.dir / "boot-archive.jar")

    def argv(self, **kw):
        return jar.exe_closure_argv(self.exe, self.out, [self.boot_doc],
                                    [self.closure_doc], [self.th_doc], **kw)

    def test_regression_plain_argv_production_on_boot_archive(self):
        self.assertEqual(self.argv(), [
            str(self.exe), "+RTS", "-M9600m", "-RTS", "--target=jvm", "--rts-abi=production",
            "--boot-archive", "-o", str(self.out), str(self.boot_doc),
            str(self.th_doc), str(self.closure_doc)])
        self.assertNotIn("--boot-jar", self.argv())

    def test_positive_companion_via_boot_jar_boot_docs_excluded(self):
        argv = self.argv(production_boot_jar=self.companion)
        self.assertEqual(argv[:9], [str(self.exe), "+RTS", "-M9600m", "-RTS", "--target=jvm",
                                    "--rts-abi=production", "--boot-archive",
                                    "--boot-jar", str(self.companion)])
        self.assertEqual(argv.count(str(self.companion)), 1)
        self.assertNotIn(str(self.boot_doc), argv)          # no duplicate boot classes
        self.assertEqual(argv[9:], ["-o", str(self.out), str(self.th_doc),
                                    str(self.closure_doc)])
        self.assertEqual(jar.production_boot_modules(self.companion), {PANIC, BASE})

    def test_positive_resolver_env_and_explicit_precedence(self):
        self.assertIsNone(jar.resolve_production_boot_jar(env={}))
        self.assertIsNone(jar.resolve_production_boot_jar(env={jar.PRODUCTION_BOOT_JAR_ENV: " "}))
        env = {jar.PRODUCTION_BOOT_JAR_ENV: str(self.companion)}
        self.assertEqual(jar.resolve_production_boot_jar(env=env), self.companion)
        other = self.dir / "other.jar"
        self.assertEqual(jar.resolve_production_boot_jar(other, env=env), other)

    def test_positive_fingerprint_binds_exe_abi_and_boot_sha(self):
        plain = jar._exe_fingerprint(self.exe, [self.boot_doc], [self.closure_doc])
        with_boot = jar._exe_fingerprint(self.exe, [], [self.closure_doc],
                                         production_boot_jar=self.companion)
        self.assertNotEqual(plain, with_boot)
        same = jar._exe_fingerprint(self.exe, [], [self.closure_doc],
                                    production_boot_jar=self.companion)
        self.assertEqual(with_boot, same)
        fake_boot_jar(self.companion, extra=b"two-changed-bytes")
        drifted = jar._exe_fingerprint(self.exe, [], [self.closure_doc],
                                       production_boot_jar=self.companion)
        self.assertNotEqual(with_boot, drifted)

    def test_negative_companion_refusals(self):
        missing = self.dir / "missing.jar"
        with self.assertRaises(ValueError):
            self.argv(production_boot_jar=missing)
        with self.assertRaises(ValueError):
            jar.production_boot_modules(missing)
        empty = self.dir / "empty.jar"; empty.write_bytes(b"")
        junk = self.dir / "junk.jar"; junk.write_bytes(b"not a zip" * 8)
        nopanic = fake_boot_jar(self.dir / "nopanic.jar", modules=(BASE,))
        noclass = self.dir / "noclass.jar"
        with zipfile.ZipFile(noclass, "w") as zf:
            zf.writestr("hs/ghc-internal/GHC/Internal/Prim/Panic.link.json", b"{}")
        for bad in (empty, junk, nopanic, noclass):
            with self.subTest(bad=bad.name):
                with self.assertRaises(ValueError):
                    jar.production_boot_modules(bad)

    def test_negative_companion_as_input_and_duplicate_door(self):
        with self.assertRaises(ValueError):
            jar.exe_closure_argv(self.exe, self.out, [self.boot_doc],
                                 [self.companion],
                                 production_boot_jar=self.companion)
        argv = self.argv(production_boot_jar=self.companion)
        self.assertEqual(argv.count("--boot-jar"), 1)
        self.assertEqual(argv.count("--rts-abi=production"), 1)
        self.assertEqual(argv.count("--boot-archive"), 1)

if __name__ == "__main__":
    unittest.main()
