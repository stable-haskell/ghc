# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""A rejected compilation prints GHC's diagnostic once and exits nonzero."""
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


class SourceDiagnostics(InstalledCompilerFixture):
    def build(self, stem, src, ok=False, extra=()):
        land = self.workdir(stem)
        name = stem + ".hs"
        (land / name).write_text(src)
        argv = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", self.libexec / "boot.jar", "-c", name, "-v0",
                "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
                "-fprint-error-index-links=never", *extra, "-o", "Library.jar"]
        return self.compile(self.ghc, argv, "Library.jar", land, ok=ok)

    def test_regression_named_default(self):
        # Exactly testsuite/tests/default/default-fail04.hs from GHC 9.14.1.
        result = self.build("default-fail04", """{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedDefaults #-}

class C a b

instance C Int String

default C (Int)
""")
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stderr.count(b"[GHC-73993]"), 1)
        self.assertIn(b"default-fail04.hs:8:9:", result.stderr)
        self.assertNotIn(b"ghc: refusing:", result.stderr)
        self.assertNotIn(b"usage:", result.stderr)

    def test_positive_valid_library(self):
        result = self.build("Good", "module Good where\nx :: Int\nx = 42\n", ok=True)
        self.assertEqual(result.stderr, b"")

    def test_negative_unrecognized_option_still_diagnosed(self):
        result = self.build("BadOption", "module BadOption where\n",
                            extra=("--no-such-option",))
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"--no-such-option", result.stderr)
        self.assertIn(b"refusing:", result.stderr)

    def test_regression_export_list_error(self):
        result = self.build("T11432a", """{-
We expect to get a suggestion to add 'type' keyword
and enable TypeOperators extension.
-}

{-# LANGUAGE TypeOperators #-}
module T11432a ((-.->)()) where

newtype (f -.-> g) a = Fn { apFn :: f a -> g a }

(-.->) = id
""")
        self.assertEqual(result.returncode, 1)
        self.assertIn(b"T11432a.hs:7:17:", result.stderr)
        self.assertEqual(result.stderr.count(b"[GHC-18208]"), 1)
        self.assertIn(b"ExplicitNamespaces", result.stderr)
        self.assertNotIn(b"ghc: refusing:", result.stderr)
        self.assertNotIn(b"usage:", result.stderr)

    def test_positive_explicit_export(self):
        result = self.build("Export", "module Export (x) where\nx :: Int\nx = 1\n", ok=True)
        self.assertEqual(result.stderr, b"")

    def test_negative_unresolved_import(self):
        result = self.build("BadImport", "module BadImport where\nimport NoSuchModule109\n")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"NoSuchModule109", result.stderr)
        self.assertNotIn(b"usage:", result.stderr)
