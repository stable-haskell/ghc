#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Flags8 pinned-frontend triad.

Regression: probe914 refused exact 9.14.1 spellings (pmcheck/dppr
values, ``-no-haddock``, positive float-in/liberate/static-arg,
catch-nonexhaustive, simplifier dumps, rn/if/tc traces). Four
further spellings admitted by flags8 were inert here:
``-fomit-yields`` acts only in StgToCmm, which capture bypasses;
``-fwrite-if-simplified-core`` only writes iface-embedded core to
scratch. Both pairs refuse again (both polarities).

Fix: admit the remaining exact spellings in adapter, production
door and ``GhcdMain frontendFlag``, verbatim. Exact ``-ddump-json``
rides since ``087249ece`` (see ``test_pixel_ddump_json_triad.py``:
its upstream goldens carry the pinned deprecation warning); only
its ``=payload`` form stays refused. The pre-existing JarMain
native-CLI route is untouched.

Positive (+): admitted spellings ride both Python layers, repeated
and ordered; GhcdMain lists them. Value bounds: pmcheck is
``=<1..9 digits>`` only; dppr-user-length is ``=``/bare-joined
signed Int64 only, at all three layers.
Negative (-): inert pairs and their near misses,
``-ddump-json=payload``, and
bare/glued/signed/non-decimal/overlong value forms refuse.
"""
from __future__ import annotations
import importlib.util, os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod; spec.loader.exec_module(mod)
    return mod

adapter = _load("adapter_flags8", ROOT / "scripts/ghc_testsuite_compiler_adapter.py")

TOGGLES = (
    "-ffloat-in", "-fno-float-in",
    "-fliberate-case", "-fno-liberate-case",
    "-fstatic-argument-transformation",
    "-fno-static-argument-transformation",
    "-fcatch-nonexhaustive-cases", "-fno-catch-nonexhaustive-cases",
    "-no-haddock",
)
# Inert on the JVM backend (see docstring): original refusals restored.
INERT = (
    "-fomit-yields", "-fno-omit-yields",
    "-fwrite-if-simplified-core", "-fno-write-if-simplified-core",
)
DUMPS = (
    "-ddump-full-laziness", "-ddump-float-in", "-ddump-liberate-case",
    "-ddump-static-argument-transformation",
    "-ddump-rn-trace", "-ddump-if-trace", "-ddump-tc-trace",
)
VALUES = ("-dppr-user-length=100", "-fmax-pmcheck-models=0")
# Boundary positives: signed Int64 extremes and bare-joined dppr.
VALUE_OK = (
    "-dppr-user-length100", "-dppr-user-length=-1",
    "-dppr-user-length=9223372036854775807",
    "-dppr-user-length=-9223372036854775808",
    "-dppr-user-length=" + "0" * 5000 + "11",
    "-fmax-pmcheck-models=999999999",
)
ALL_FLAGS = TOGGLES + DUMPS + VALUES

BAD = (
    *INERT,
    "-fomit-yields=1", "-fno-omit-yield", "-ffloat-in=yes",
    "-fliberate-cases", "-fstatic-argument-transformation=",
    "-fwrite-if-simplified-core=1", "-fno-write-if-simplified-core=1",
    "-fwrite-if-simplified-cor", "-fcatch-nonexhaustive-case",
    "-fno-catch-nonexhaustive-casesx", "-no-haddock=1",
    "-haddockx", "-ddump-full-laziness=out", "-ddump-float-inx",
    "-ddump-liberate-case=1", "-ddump-static-argument-transformationx",
    "-ddump-rn-trace=1", "-ddump-if-tracex", "-ddump-tc-trace=out",
    "-ddump-json=payload",
    "-dppr-user-length", "-dppr-user-length=", "-dppr-user-length=abc",
    "-dppr-user-length=1.5", "-dppr-user-length= 100",
    "-dppr-user-lengthx=100", "-dppr-user-length=+",
    "-dppr-user-length=-", "-dppr-user-length=9223372036854775808",
    "-dppr-user-length=-9223372036854775809",
    "-dppr-user-length=" + "9" * 5000,
    "-dppr-user-length9223372036854775808",
    "-fmax-pmcheck-models", "-fmax-pmcheck-models0",
    "-fmax-pmcheck-models=", "-fmax-pmcheck-models=-1",
    "-fmax-pmcheck-models=+1", "-fmax-pmcheck-models=abc",
    "-fmax-pmcheck-models=1234567890", "-fmax-pmcheck-model=0",
)

class Flags8Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="flags8-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old = Path.cwd(); self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain = pure ()\n")

    def test_regression_adapter_and_production_forward(self):
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-fmax-pmcheck-models=0",
             "-dppr-user-length=100"])
        self.assertIn("-fmax-pmcheck-models=0", got)
        self.assertIn("-dppr-user-length=100", got)
        got = argv_mod.production_argv(
            ["-c", "-ddump-tc-trace", "Main.hs"], self.boot)
        self.assertIn("-ddump-tc-trace", got)
        # Exact -ddump-json rides at both layers since 087249ece
        # (see test_pixel_ddump_json_triad.py); BAD keeps =payload.
        self.assertIn("-ddump-json", adapter.compile_arguments(
            ["-c", "Main.hs", "-ddump-json"]))
        self.assertIn("-ddump-json", argv_mod.production_argv(
            ["-c", "-ddump-json", "Main.hs"], self.boot))
        # Inert pairs refuse again at both layers (failing-first leg).
        for tok in INERT:
            with self.subTest(inert=tok, layer="adapter"):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-o", "p", "Main.hs", tok])
            with self.subTest(inert=tok, layer="production"):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(
                        ["-c", tok, "Main.hs"], self.boot)

    def test_positive_all_verbatim_repeated_ordered(self):
        flags = list(ALL_FLAGS)
        got = adapter.compile_arguments(["-o", "p", "Main.hs", *flags, *flags])
        for f in flags:
            self.assertEqual(got.count(f), 2, f)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags + flags)
        got = argv_mod.production_argv(["-c", *flags, "Main.hs"], self.boot)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags)
        got = argv_mod.production_argv(
            [*flags, "Main.hs", "-o", "app.jar"], self.boot)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags)
        for f in VALUE_OK:
            self.assertIn(f, adapter.compile_arguments(
                ["-c", "Main.hs", f]))
            self.assertIn(f, argv_mod.production_argv(
                ["-c", f, "Main.hs"], self.boot))
        # Backpack lane preserves the same _FRONTEND_F spellings.
        got = argv_mod.production_argv(
            ["--backpack", "Recipe.bkp", "-fno-code",
             "-outputdir", "Recipe.out", "-ddump-rn-trace",
             "-ddump-if-trace", "-ddump-tc-trace"], self.boot)
        for f in ("-ddump-rn-trace", "-ddump-if-trace", "-ddump-tc-trace"):
            self.assertIn(f, got)

    def test_positive_ghcdmain_lists_literals(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        body = src.split("frontendFlag a =", 1)[1].split("#else", 1)[0]
        for f in TOGGLES + DUMPS:
            self.assertIn(f'"{f}"', body, f)
        for f in INERT:
            self.assertNotIn(f'"{f}"', body, f)
        self.assertIn("numericOperandFlag", body)
        self.assertIn('"-dppr-user-length', src)
        self.assertIn("maxPmCheckModelsFlag", body)

    def test_negative_refuse_both_layers(self):
        for tok in BAD:
            with self.subTest(bad=tok, layer="adapter"):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-o", "p", "Main.hs", tok])
            with self.subTest(bad=tok, layer="production"):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(["-c", tok, "Main.hs"], self.boot)

if __name__ == "__main__":
    unittest.main()
