#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production-door triad for compiler RTS brackets and keep-hi toggles.

The bracket rides verbatim and in argv order to the native unified
executable, whose own Haskell RTS consumes it; payload words are
never scanned as compiler flags or source roots here.  The RTS
terminator words ``--RTS``/``--`` inside a bracket refuse: the
consuming RTS checks them before bracket mode and would turn every
following word into hidden program argv.  Keep-hi toggles (plural
and pinned singular spellings) forward verbatim in argv order --
never stripped -- so GhcdMain applies pinned last-wins retention
to the public ``.hi``/``.hi-boot`` files it actually writes
(``-hidir`` and boot lanes); the private interface cache is
untouched because the toggles never enter the frontend flags.
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]


class ProductionRts39Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="rts39-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def single_shot_tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:4], [*PREFIX[1:], str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]

    def test_retention_distinguishes_bare_c_and_make(self):
        args = ["-c", "Main.hs", "-no-keep-hi-files"]
        self.assertEqual(self.single_shot_tail(args), args)
        self.assertEqual(self.tail(["--make", *args]), args)
        # RTS payload must never change compiler mode: a bare -c
        # stays one-shot (plain roots included) with payload intact.
        fake = ["-c", "Main.hs", "+RTS", "-no-keep-hi-files", "-RTS"]
        self.assertEqual(self.single_shot_tail(fake), fake)

    def test_regression_fnocode_with_keep_hi_keeps_make_prefix(self):
        # Regression (a69-inv55 #1): the single-shot omission below
        # must not fire beside -fno-code.  GhcdMain's noCodeDispatch
        # engages only on the exact "--make" : "--target=jvm" : ...
        # prefix, so omitting it misroutes -c -fno-code to the make
        # door instead of the pinned no-code session.  Both keep-hi
        # polarities (and the singular pinned spellings) trigger.
        for args in (
            ["-c", "Main.hs", "-fno-code", "-no-keep-hi-files"],
            ["-c", "Main.hs", "-fno-code", "-keep-hi-files"],
            ["-fno-code", "-c", "Main.hs", "-keep-hi-file",
             "-no-keep-hi-file"],
            ["-c", "Main.hs", "-hidir", "hi", "-fwrite-interface",
             "-fno-code", "-no-keep-hi-files"],
        ):
            with self.subTest(args=args):
                self.assertEqual(self.tail(args), args)

    def test_positive_fnocode_lanes_keep_genuine_dispatch(self):
        # Bare -fno-code (no -c) with a keep-hi toggle already rides
        # the --make prefix with the synthesized -c ahead of the
        # preserved flags, which is exactly noCodeDispatch's shape.
        self.assertEqual(
            self.tail(["Main.hs", "-fno-code", "-no-keep-hi-files"]),
            ["-c", "Main.hs", "-fno-code", "-no-keep-hi-files"])
        # Explicit --make -c -fno-code stays on the same prefix.
        args = ["-c", "Main.hs", "-fno-code", "-no-keep-hi-files"]
        self.assertEqual(self.tail(["--make", *args]), args)
        # An RTS-payload -fno-code is never the compiler selector:
        # it must not resurrect --make on a genuine single-shot lane.
        fake = ["-c", "Main.hs", "-no-keep-hi-files",
                "+RTS", "-fno-code", "-RTS"]
        self.assertEqual(self.single_shot_tail(fake), fake)

    def test_positive_bare_c_boot_is_distinguished_from_make(self):
        # Bare -c on a .hs-boot root is upstream OneShot (pinned
        # ghc/Main.hs: every non-DoMake mode is OneShot); explicit
        # --make -c is CompManager.  The omission is possible here
        # because -c alone still selects GhcdMain's make door, so
        # bare boot roots omit --make even without a keep-hi toggle.
        (self.dir / "Mod.hs-boot").write_text(
            "module Mod where\nx :: Int\nx = 1\n")
        bare = ["-c", "Mod.hs-boot"]
        self.assertEqual(self.single_shot_tail(bare), bare)
        self.assertEqual(self.tail(["--make", *bare]), bare)
        # Beside -fno-code the omission is not possible: the only
        # -fno-code door (noCodeDispatch) needs the exact --make
        # prefix and refuses non-.hs roots downstream, so the
        # translator must keep that prefix (fail closed there)
        # rather than misroute to the boot capture lane.
        nocode_boot = ["-c", "Mod.hs-boot", "-fno-code",
                       "-no-keep-hi-files"]
        self.assertEqual(self.tail(nocode_boot), nocode_boot)

    def test_negative_glued_fnocode_beside_keep_hi_refuses(self):
        for args in (
            ["-c", "Main.hs", "-fno-code=x", "-no-keep-hi-files"],
            ["-c", "Main.hs", "-fno-code", "-no-keep-hi-files=x"],
        ):
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    self.translate(args)

    def test_regression_evidenced_shapes_translate(self):
        # Heap-cap bracket on the link lane rides verbatim, in order.
        self.assertEqual(
            self.tail(["Main.hs", "+RTS", "-M1G", "-RTS", "-o", "Prog"]),
            ["--entry", "main", "Main.hs", "+RTS", "-M1G", "-RTS",
             "-o", "Prog"])
        # Payload -c is an RTS word, never the compiler -c selector:
        # the lane stays executable link mode.
        self.assertEqual(
            self.tail(["Main.hs", "+RTS", "-c", "-RTS", "-o", "Prog"]),
            ["--entry", "main", "Main.hs", "+RTS", "-c", "-RTS",
             "-o", "Prog"])
        # No-keep-hi forwards verbatim (never stripped): GhcdMain
        # owns the public .hi retention decision downstream.
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "-no-keep-hi-files"]),
            ["-c", "Main.hs", "-no-keep-hi-files"])
        self.assertEqual(
            self.tail(["-o", "Prog", "Main.hs", "-no-keep-hi-files"]),
            ["--entry", "main", "-o", "Prog", "Main.hs",
             "-no-keep-hi-files"])

    def test_positive_bracket_claim_and_order(self):
        # Empty bracket, stray closer, and repeats ride verbatim.
        # Bare -c Main.hs is the plain one-shot lane (no --make).
        self.assertEqual(self.single_shot_tail(["-c", "Main.hs", "+RTS", "-RTS"]),
                         ["-c", "Main.hs", "+RTS", "-RTS"])
        self.assertEqual(self.single_shot_tail(["-c", "Main.hs", "-RTS"]),
                         ["-c", "Main.hs", "-RTS"])
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "+RTS", "-M8M", "-RTS",
                       "+RTS", "-G2", "-RTS"]),
            ["-c", "Main.hs", "+RTS", "-M8M", "-RTS",
             "+RTS", "-G2", "-RTS"])
        # Nested opener stays payload; first closer closes.
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "+RTS", "+RTS", "-M8M", "-RTS"]),
            ["-c", "Main.hs", "+RTS", "+RTS", "-M8M", "-RTS"])
        # Bracket before the root keeps its position.
        self.assertEqual(
            self.single_shot_tail(["+RTS", "-M1G", "-RTS", "-c", "Main.hs"]),
            ["+RTS", "-M1G", "-RTS", "-c", "Main.hs"])
        # Unclosed opener claims to EOF on a lane needing no trigger.
        self.assertEqual(self.single_shot_tail(["-c", "Main.hs", "+RTS", "-M8M"]),
                         ["-c", "Main.hs", "+RTS", "-M8M"])
        # Payload words naming doors/outputs/roots stay payload:
        # never roots, never the Backpack door, never a -o claim.
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "+RTS", "--backpack", "-o",
                       "Other.hs", "-RTS"]),
            ["-c", "Main.hs", "+RTS", "--backpack", "-o", "Other.hs",
             "-RTS"])
        # Payload -c beside -main-is does not force compile-only.
        self.assertEqual(
            self.tail(["Main.hs", "-main-is", "Main", "+RTS", "-c",
                       "-RTS"]),
            ["--entry", "main", "Main.hs", "-main-is", "Main", "+RTS",
             "-c", "-RTS", "--testsuite-implicit-output"])
        # Synthesized compile-only lane keeps the bracket verbatim.
        self.assertEqual(
            self.tail(["Main.hs", "+RTS", "-M1G", "-RTS"]),
            ["-c", "Main.hs", "+RTS", "-M1G", "-RTS"])

    def test_positive_keep_hi_last_wins_sequence_forwards(self):
        # Every toggle rides verbatim in argv order (plural and the
        # pinned singular spellings alike); GhcdMain's parser takes
        # the last one as the retention decision.
        got = self.tail(["--make", "-O0", "Main.hs", "-keep-hi-files",
                         "-no-keep-hi-files", "-keep-hi-files"])
        self.assertEqual(got, ["--entry", "main", "-O0", "Main.hs",
                               "-keep-hi-files", "-no-keep-hi-files",
                               "-keep-hi-files", "--testsuite-auto-link"])
        nocode = self.tail(["Main.hs", "-fno-code", "-no-keep-hi-files"])
        self.assertIn("-fno-code", nocode)
        self.assertIn("-no-keep-hi-files", nocode)
        self.assertNotIn("--entry", nocode)
        # Singular pinned spellings are valid toggles, not refusals.
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "-keep-hi-file",
                       "-no-keep-hi-file"]),
            ["-c", "Main.hs", "-keep-hi-file", "-no-keep-hi-file"])
        # The -hidir lane (public .hi) and the explicit .hs-boot lane
        # (public .hi-boot) carry the toggle downstream unstripped.
        self.assertEqual(
            self.single_shot_tail(["-c", "Main.hs", "-hidir", "hi",
                       "-no-keep-hi-files"]),
            ["-c", "Main.hs", "-hidir", "hi", "-no-keep-hi-files"])
        (self.dir / "Mod.hs-boot").write_text(
            "module Mod where\nx :: Int\nx = 1\n")
        self.assertEqual(
            self.single_shot_tail(["-c", "Mod.hs-boot", "-no-keep-hi-files"]),
            ["-c", "Mod.hs-boot", "-no-keep-hi-files"])

    def test_negative_glued_and_smuggled_shapes_refuse(self):
        for tok in ("+RTS-M1G", "+RTSx", "++RTS", "-RTSx", "-M1G",
                    "-no-keep-hi-files=x", "-keep-hi-files=x",
                    "-no-keep-hi-file=x", "-keep-hi-filez", "-keep-hi"):
            with self.subTest(tok=tok):
                with self.assertRaises(ValueError):
                    self.translate(["-c", "Main.hs", tok])
        for bad in ("-M1G\0x", "-M1G\rx", "-M1G\nx", ""):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    self.translate(["-c", "Main.hs", "+RTS", bad, "-RTS"])
        with self.assertRaises(ValueError):
            self.translate(["-c", "Main.hs", "+RTS", 7, "-RTS"])  # type: ignore[list-item]

    def test_negative_unclosed_bracket_swallowing_trigger_refuses(self):
        # Auto-link and implicit-output triggers are appended after
        # the forwarded flags; an unclosed bracket would swallow
        # them as RTS payload downstream, so the shape refuses.
        with self.assertRaises(ValueError):
            self.translate(["--make", "Main.hs", "+RTS", "-M1G"])
        with self.assertRaises(ValueError):
            self.translate(["Main.hs", "-main-is", "Main", "+RTS", "-M1G"])
        # A real compiler -c beside -main-is still refuses even
        # when a bracket rides elsewhere in argv.
        with self.assertRaises(ValueError):
            self.translate(["-c", "Main.hs", "-main-is", "Main",
                            "+RTS", "-c", "-RTS"])

    def test_negative_rts_terminator_payload_refuses(self):
        # The consuming RTS checks --RTS/-- before bracket mode and
        # ends RTS processing: every following word would reach
        # GhcdMain as hidden program argv (e.g. a smuggled -c), so
        # the shape refuses here instead of forwarding.
        for args in (
            ["-c", "Main.hs", "+RTS", "--RTS", "-c", "-RTS"],
            ["-c", "Main.hs", "+RTS", "--", "-c", "-RTS"],
            ["-c", "Main.hs", "+RTS", "-M1G", "--RTS", "-RTS"],
            ["-c", "Main.hs", "+RTS", "-M1G", "--"],
            ["-c", "Main.hs", "+RTS", "--RTS"],
            ["+RTS", "--", "-c", "Main.hs"],
            ["-c", "Main.hs", "--RTS", "-c"],
            ["-c", "Main.hs", "--", "-c"],
        ):
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    self.translate(args)

    def test_negative_backpack_door_keeps_refusing_bracket(self):
        with self.assertRaises(ValueError):
            self.translate(["--backpack", "m.bkp", "-outputdir", "m.out",
                            "-fno-code", "+RTS", "-M1G", "-RTS"])


if __name__ == "__main__":
    unittest.main()
