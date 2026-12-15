#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Backpack .hi triad: typecheck-only elaboration must write real interfaces.

Pinned doBackpack semantics (ghc-9.14.1 GHC.Driver.Backpack): a TcSession
inserts Opt_WriteInterface only when the *outer* backend supports interface
writing, and a CompSession writes .hi because its backend writes files.
Forcing backend=noBackend before doBackpack (this door) makes both false,
so elaborated compile shapes (bkp01/T13140/T19244a: adapter-injected
-fno-code, no -fwrite-interface) wrote no .hi and intra-recipe
instantiation failed reading <stem>.out/<unit>/<Mod>.hi.

Repair (NativeSession only): seed Opt_WriteInterface into the
pre-parse session default, so the pinned parser (which expands
response files and applies spellings in order, last wins) controls
precedence: no spelling and -fwrite-interface-last write genuine
.hi, while -fno-write-interface last -- raw or via @args -- stays
off and fails closed. No codegen, no new flag vocabulary, and no
raw-argv gate after parsing (the review2.out bypass).
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
CHECK = (ROOT / "native-hs/ghcd/NativeSessionCheck.hs").read_text()
SESSION = SRC[SRC.index("backpackSession ::"):SRC.index("nativeSessionCore ::")]
SEED = "EnumSet.insert Opt_WriteInterface (generalFlags df0)"
PINNED_BACKEND = Path(
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src"
    "/compiler/GHC/Driver/Backend.hs")


class BackpackHiTriad(unittest.TestCase):
    def test_regression_write_interface_seeded_before_parse(self):
        # Failing-first (review2.out): pre-fix the insert ran after
        # parsing, gated on raw rest, so @args could not opt out and
        # spellings before an explicit -fno- were overridden. Repair:
        # exactly one insert, seeding the df0 default handed to
        # parseDynamicFlags; nothing re-inserts after the parse.
        self.assertIn(SEED, SESSION)
        self.assertEqual(SESSION.count("EnumSet.insert Opt_WriteInterface"), 1)
        # Seed is the parse call's default-flags argument: after
        # parseDynamicFlags, before the argv argument, and never
        # re-inserted after parsing (e.g. on df3/dfForced).
        self.assertLess(SESSION.index("G.parseDynamicFlags"),
                        SESSION.index(SEED))
        self.assertLess(SESSION.index(SEED),
                        SESSION.index("(map noLoc (recipe : rest))"))
        self.assertLess(SESSION.index("G.parseDynamicFlags"),
                        SESSION.index("doBackpack [recipe]"))
        self.assertNotIn("insert Opt_WriteInterface\n"
                         "                                (generalFlags df3)",
                         SESSION)
        self.assertNotIn('"-fno-write-interface" `elem` rest', SESSION)
        self.assertNotIn("dfForced0", SESSION)
        # df0 itself stays the untouched pre-parse baseline for the
        # effective-session gate; only the parse input is seeded.
        self.assertIn("backpackEffectiveDefects df0 df3", SESSION)
        # Genuine pinned premise: NoBackend never inserts the flag itself.
        if PINNED_BACKEND.is_file():
            backend = PINNED_BACKEND.read_text()
            self.assertIn(
                "backendSupportsInterfaceWriting (Named NoBackend)   = False",
                backend)

    def test_positive_explicit_flag_and_no_codegen(self):
        # -fwrite-interface last wins over the seeded default (already
        # on, set insert is idempotent), and the door still forces
        # backend/link off: .hi via the pinned hscMaybeWriteIface
        # force path, never object code.
        self.assertIn("backend = noBackend", SESSION)
        self.assertIn("ghcLink = NoLink", SESSION)
        self.assertIn("ghcMode = CompManager", SESSION)
        self.assertNotIn("backend = ncgBackend", SESSION)
        self.assertNotIn("-fobject-code", SESSION)
        # Behavioural leg (NativeSessionCheck bkpOrdOn): both orders
        # present, -fwrite-interface last, .hi written, no .o.
        self.assertIn('"-fno-write-interface",\n       "-fwrite-interface"',
                      CHECK)
        self.assertIn('"bkpOrdOn H.hi"', CHECK)
        self.assertIn('"bkpOrdOn no .o"', CHECK)

    def test_negative_explicit_disable_respected(self):
        # -fno-write-interface last (raw or @args-expanded) turns the
        # seeded default off in the pinned parser, so the opt-out
        # fails closed with no .hi and no .o. No raw-rest gate may
        # resurrect it after parsing.
        self.assertNotIn('`elem` rest', SESSION)
        self.assertIn('"@args.rsp"', CHECK)
        self.assertIn('"bkpAtOff no H.hi"', CHECK)
        self.assertIn('"bkpAtOff no .o"', CHECK)
        self.assertIn('"-fwrite-interface",\n         "-fno-write-interface"',
                      CHECK)
        self.assertIn('"bkpOrdOff no H.hi"', CHECK)
        self.assertIn('"bkpOrdOff no .o"', CHECK)
        # Shape gate unchanged: still exactly one -fno-code / -outputdir.
        self.assertIn('count "-fno-code" rest /= 1', SRC)
        self.assertIn('stem ++ ".out"', SRC)


if __name__ == "__main__":
    unittest.main()
