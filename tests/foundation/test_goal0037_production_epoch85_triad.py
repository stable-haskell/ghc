# SPDX-License-Identifier: Apache-2.0
"""Unified closure cache invalidation when the builder or staged RTS changes."""
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure_jar as jar


class ProductionEpoch(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.exe = self.root / "ghc"
        self.exe.write_bytes(b"compiler")
        self.classes = self.root / "rts-classes"
        self.main = self.classes / "ghcjvm/rts/JarMain.class"
        self.main.parent.mkdir(parents=True)
        self.main.write_bytes(b"main")
        self.loader = self.main.with_name("Loader.class")
        self.loader.write_bytes(b"v1")
        self.enterContext(patch.dict(os.environ, GHC_JVM_RTS_CLASSES=str(self.classes)))

    def digest(self):
        return jar._exe_fingerprint(self.exe, [], [])

    def test_regression_same_path_and_size_changed_loader(self):
        original = self.digest()
        self.loader.write_bytes(b"v2")
        self.assertNotEqual(original, self.digest())

    def test_positive_stable_reuse_and_recipe_change(self):
        original = self.digest()
        self.assertEqual(original, self.digest())
        moved = self.loader.rename(self.main.with_name("Other.class"))
        self.assertNotEqual(original, self.digest())
        moved.rename(self.loader)
        self.assertEqual(original, self.digest())
        recipe = self.root / "builder.py"
        recipe.write_bytes(Path(jar.__file__).read_bytes() + b"\n# new recipe\n")
        with patch.object(jar, "__file__", str(recipe)):
            self.assertNotEqual(original, self.digest())
        del os.environ["GHC_JVM_RTS_CLASSES"]
        self.assertNotEqual(original, self.digest())

    def test_negative_symlink_or_missing_entrypoint(self):
        self.loader.unlink()
        self.loader.symlink_to(self.exe)
        with self.assertRaisesRegex(ValueError, "GHC_JVM_RTS_CLASSES"):
            self.digest()
        self.loader.unlink()
        self.main.unlink()
        with self.assertRaisesRegex(ValueError, "JarMain"):
            self.digest()
