#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Plain one-shot implicit link on the production lane (no -o/-c/--make).

Regression: upstream perf/size Makefile ``size_hello_artifact_gzip``
runs ``TEST_HC ./size_hello_artifact.hs -v0 -fforce-recomp`` inside
its ``pre_cmd`` -- a plain single-.hs implicit link with no ``-o`` --
and the adapter refused it with the initial link profile ("needs
exactly one .hs source and explicit -o output"), so no executable
artifact was ever published for the gzip step. Positive (+): on the
production lane only, that exact shape re-homes onto the approved
``--make`` auto graph (``--entry main`` plus the private
``--testsuite-auto-link`` trigger, no synthesized ``-c``/``-v1``/``-o``),
so GhcdMain's one pinned graph publishes the implicit executable
when its root is Main and the per-root no-link artifacts when it is
not -- the adapter guesses no output name and inspects no source.
User verbosity (quiet ``-v0`` included) rides verbatim. Negative (-):
the legacy/default lane keeps the initial-profile refusal byte for
byte, multi-source/module/``.lhs`` roots and the retained exclusions
(``-main-is``, ``-this-unit-id``, ``-no-hs-main``, ``-no-link``,
``-odir``, ``-fwrite-interface``) keep refusing on the production
lane too, and hand-supplied private triggers never ride. Explicit
``-o``, ``-c`` and ``-fno-code`` shapes keep their old translation.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
AUTO = "--testsuite-auto-link"
IMPLICIT = "--testsuite-implicit-output"

class OneShotImplicitTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="oneshot-implicit-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain = pure ()\n")
        (self.dir / "Lib.hs").write_text("module Lib where\nx = 1\n")

    def forwarded(self, args, production=True):
        return adapter.compile_arguments(
            list(args), production_lane=production)

    def pipeline(self, args):
        fwd = self.forwarded(args)
        restored = adapter.restore_no_link_make(list(args), fwd)
        got = argv_mod.production_argv(restored, self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return fwd, restored, got[5:]

    def test_regression_size_hello_shape_takes_auto_link(self):
        # Failing-first shape: perf/size Makefile pre_cmd recipe.
        args = ["./Main.hs", "-v0", "-fforce-recomp"]
        fwd, restored, tail = self.pipeline(args)
        self.assertEqual(fwd[:2], ["-O0", "--make"])
        self.assertEqual(fwd.count("--make"), 1)
        self.assertNotIn("-o", fwd)
        self.assertNotIn("-c", fwd)
        self.assertEqual(restored, fwd)
        self.assertEqual(tail, ["--entry", "main", "-O0", "./Main.hs",
                                "-v0", "-fforce-recomp", AUTO])
        self.assertNotIn(IMPLICIT, tail)
        self.assertNotIn("-v1", tail)

    def test_regression_both_upstream_size_hello_inputs(self):
        # Exact upstream pre_cmd recipes (perf/size/Makefile):
        # both are module Main, so the auto-link lane publishes the
        # implicit executable each gzip step names.
        for name in ("size_hello_artifact", "size_hello_unicode"):
            with self.subTest(name=name):
                src = f"./{name}.hs"
                (self.dir / f"{name}.hs").write_text(
                    "module Main where\nmain = pure ()\n")
                fwd, restored, tail = self.pipeline(
                    [src, "-v0", "-fforce-recomp"])
                self.assertEqual(fwd, ["-O0", "--make", src,
                                       "-v0", "-fforce-recomp"])
                self.assertEqual(restored, fwd)
                self.assertEqual(tail, ["--entry", "main", "-O0", src,
                                        "-v0", "-fforce-recomp", AUTO])

    def test_positive_verbosity_preserved_no_synthesis(self):
        _, _, quiet_last = self.pipeline(["Main.hs", "-v1", "-v0"])
        self.assertEqual(quiet_last, ["--entry", "main", "-O0", "Main.hs",
                                      "-v1", "-v0", AUTO])
        _, _, plain = self.pipeline(["Main.hs"])
        self.assertEqual(plain, ["--entry", "main", "-O0", "Main.hs", AUTO])
        self.assertNotIn("-v1", plain)
        # -fobject-code rides the same auto lane; GhcdMain's graph
        # publisher refuses the no-Main case after load.
        _, _, obj = self.pipeline(["Main.hs", "-v0", "-fobject-code"])
        self.assertEqual(obj, ["--entry", "main", "-O0", "Main.hs", "-v0",
                               "-fobject-code", AUTO])

    def test_positive_retained_lanes_unchanged(self):
        # Explicit -o: link lane verbatim, no --make insertion, no trigger.
        fwd, _, tail = self.pipeline(["Main.hs", "-o", "app.jar"])
        self.assertNotIn("--make", fwd)
        self.assertEqual(tail, ["--entry", "main", "-O0", "Main.hs",
                                "-o", "app.jar"])
        # Explicit -c: compile-only verbatim, no --make insertion.
        fwd, _, tail = self.pipeline(["-c", "Main.hs"])
        self.assertNotIn("--make", fwd)
        self.assertEqual(tail, ["-O0", "-c", "Main.hs"])
        # -fno-code on the --make lane: typecheck lane verbatim.
        fwd, _, tail = self.pipeline(["--make", "-fno-code", "Main.hs"])
        self.assertNotIn("--make", fwd)
        self.assertEqual(tail, ["-c", "-O0", "-fno-code", "Main.hs"])

    def test_negative_legacy_lane_refusal_unchanged(self):
        # Contradictory pinned refusal retained off the production
        # lane (test_pixel_c_compileonly_cluster_triad): the default
        # lane still needs exactly one .hs plus explicit -o.
        for args in (["Main.hs"], ["./Main.hs", "-v0", "-fforce-recomp"]):
            with self.subTest(args=args):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "initial link profile"):
                    self.forwarded(args, production=False)

    def test_negative_production_exclusions_refuse(self):
        shapes = [
            ["Main.hs", "Lib.hs"],                       # two sources
            ["Main"],                                    # module word
            ["Main.hs", "-main-is", "Main.main"],        # named entry
            ["Main.hs", "-this-unit-id", "main"],        # home unit
            ["Main.hs", "-no-hs-main"],                  # no-HsMain
            ["Main.hs", "-no-link"],                     # explicit no-link
            ["Main.hs", "-odir", "out"],                 # output dir
            ["Main.hs", "-fwrite-interface"],            # needs -fno-code
            ["Main.hs", AUTO],                           # forged trigger
            ["Main.hs", IMPLICIT],                       # forged trigger
            ["-fno-code", "Main.hs"],                    # plain typecheck
            ["-o", "app.jar"],                           # no source
            [],                                          # empty
        ]
        for args in shapes:
            with self.subTest(args=args):
                with self.assertRaises(adapter.AdapterError):
                    self.forwarded(args)

if __name__ == "__main__":
    unittest.main()
