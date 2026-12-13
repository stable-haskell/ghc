#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Main.main in separate production compilation, including Pixel's boot jar."""
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


class MainMode(InstalledCompilerFixture):
    def build(self, stem, text, *, ok=True, library=False, boot=True):
        land = self.workdir(stem)
        source = stem + ".hs"
        (land / source).write_text(text)
        args = ["--target=jvm", "--rts-abi=production"]
        if library:
            args.append("--boot-archive")
        else:
            args.extend(["--make", "-c"])
            if boot:
                args.extend(["--boot-jar", self.libexec / "boot.jar"])
        return self.compile(self.ghc, [*args, source, "-o", "Lib.jar"], "Lib.jar", land, ok=ok)

    def test_regression_t20385s(self):
        self.build("T20385S", """{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RecursiveDo #-}
module Main where

main = pure ()

foo :: forall a. a -> a
foo x = mdo (x :: a)
""")

    def test_positive_separate_compilation(self):
        self.build("Action", "module Main where\nmain = return ()\n", boot=False)
        self.build("Values", "module Values where\nx :: Int\nx = 1\n")
        self.build("Library", "module Main where\nx :: Int\nx = 1\n", library=True)

    def test_negative_main_contract(self):
        for stem, body in [("Missing", "x = True"), ("Bad", "main :: Int\nmain = 1")]:
            res = self.build(stem, "module Main where\n" + body + "\n", ok=False)
            self.assertIn(b"main", res.stderr)
            self.assertEqual(res.stdout, b"")

    def test_negative_unrelated_error_without_ambiguous_main(self):
        res = self.build("Labels", """{-# LANGUAGE OverloadedLabels #-}
import GHC.OverloadedLabels
a = #x
main = return ()
""", ok=False)
        self.assertIn(b"OverloadedLabel", res.stderr)
        self.assertNotIn(b"Ambiguous type variable", res.stderr)
