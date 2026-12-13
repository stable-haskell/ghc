#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Main.main in separate production compilation, including Pixel's boot jar.

``main = return ()`` needs the production boot jar: without
``--boot-jar`` the lowering index is absent, so imports resolve only
as same-run siblings or the pinned rows in ``bootPinnedImports``
(``chr`` and the ``Num`` selectors); ``return`` from
``GHC.Internal.Base`` is in neither set and refuses as
``production-rts: unknown import ... "return"``. With ``--boot-jar``
it resolves from the boot archive function table. The boot-free
positive therefore uses a module with no imports at all (a sibling
identity), which is genuinely boot-independent. The pinned
OverloadedLabels diagnostic is the golden
``overloadedlabelsfail01.stderr`` shape: ``[GHC-39999]`` plus
``No instance for ‘IsLabel "x" a0’`` arising from the overloaded
label ``#x`` (the class is spelled ``IsLabel``, not
``OverloadedLabel``, in GHC 9.14 diagnostics).
"""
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
        # return resolves from the boot archive, so this door carries
        # --boot-jar; the identity module imports nothing and is the
        # real boot-free (--make -c, no --boot-jar) positive.
        self.build("Action", "module Main where\nmain = return ()\n", boot=True)
        self.build("BootFree", "module BootFree where\n"
                               "idInt :: Int -> Int\nidInt x = x\n"
                               "value :: Int -> Int\nvalue = idInt\n", boot=False)
        self.build("Values", "module Values where\nx :: Int\nx = 1\n")
        self.build("Library", "module Main where\nx :: Int\nx = 1\n", library=True)

    def test_negative_main_contract(self):
        for stem, body in [("Missing", "x = True"), ("Bad", "main :: Int\nmain = 1")]:
            res = self.build(stem, "module Main where\n" + body + "\n", ok=False)
            self.assertIn(b"main", res.stderr)
            self.assertEqual(res.stdout, b"")

    def test_negative_return_without_boot_jar_refused(self):
        res = self.build("NoBoot", "module Main where\nmain = return ()\n",
                         ok=False, boot=False)
        self.assertIn(b'production-rts: unknown import '
                      b'(Just "ghc-internal",Just "GHC.Internal.Base","return")',
                      res.stderr)
        self.assertEqual(res.stdout, b"")

    def test_negative_unrelated_error_without_ambiguous_main(self):
        res = self.build("Labels", """{-# LANGUAGE OverloadedLabels #-}
import GHC.OverloadedLabels
a = #x
main = return ()
""", ok=False)
        self.assertIn(b"[GHC-39999]", res.stderr)
        self.assertIn("No instance for ‘IsLabel \"x\" a0’".encode(), res.stderr)
        self.assertIn("arising from the overloaded label ‘#x’".encode(), res.stderr)
        self.assertNotIn(b"Ambiguous type variable", res.stderr)
