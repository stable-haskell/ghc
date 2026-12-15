#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned-frontend flag triad.

Regression: pixel-temurin-normal merged-junit records
``-ffull-laziness'; not dropped or translated`` -- the adapter refused
the exact pinned-GHC spelling before this fix. The same gap class
split predicted by the flag tables: some spellings ride the adapter
but refuse at the production door (``unified_testsuite_argv`` /
``GhcdMain frontendFlag``), so no layer may drop them silently.

Fix: admit the exact literal spellings (both polarities where pinned
GHC 9.14.1 ``--show-options`` lists both) in all three admission
tables, forwarded verbatim in argv order to the pinned frontend's
``parseDynamicFlags`` (``MstgCapture`` classification is prefix-based
and needs no table). ``-freduction-depth=<n>`` is the one bounded
value form: ``intSuffix`` in Session.hs, digits-only 1..9 payload.
``-fdiagnostics-as-json`` rides only on the compile doors, where the
pinned frontend renders it; the narrow ``--run`` door keeps refusing.

Positive (+): every spelling rides adapter + production argv,
repeated and order-preserved, on compile and link forms; GhcdMain
source lists each literal in ``frontendFlag``.
Negative (-): ``=`` payloads on NoArg toggles, near misses, bare /
signed / non-decimal / overlong ``-freduction-depth`` payloads, and
unknown siblings refuse fail-closed at both Python layers.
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

adapter = _load("adapter_pinned", ROOT / "scripts/ghc_testsuite_compiler_adapter.py")

TOGGLES = (
    "-ffull-laziness", "-fno-full-laziness",
    "-flocal-float-out-top-level", "-fno-local-float-out-top-level",
    "-fsolve-constant-dicts", "-fno-solve-constant-dicts",
    "-fdicts-strict", "-fno-dicts-strict",
    "-fkeep-auto-rules", "-fno-keep-auto-rules",
    "-fignore-interface-pragmas", "-fno-ignore-interface-pragmas",
    "-fno-print-explicit-kinds",
    "-fdiagnostics-color=always",
    "-fdiagnostics-as-json", "-fno-diagnostics-as-json",
)
VALUE_FLAG = "-freduction-depth=10"
ALL_FLAGS = TOGGLES + (VALUE_FLAG,)

BAD = (
    "-ffull-laziness=1", "-ffull-lazines", "-ffull-lazinessx",
    "-fno-local-float-out-top-level=yes", "-flocal-float-out-top",
    "-fsolve-constant-dict", "-fdicts-strict=1", "-fkeep-auto-rule",
    "-fno-ignore-interface-pragma", "-fno-print-explicit-kind",
    "-fdiagnostics-color=alwaysx", "-fdiagnostics-color=",
    "-fdiagnostics-as-json=1", "-fno-diagnostics-as-jsonx",
    "-freduction-depth", "-freduction-depth=", "-freduction-depth=-1",
    "-freduction-depth=+1", "-freduction-depth=abc",
    "-freduction-depth=1.5", "-freduction-depth=1234567890",
    "-freduction-depth=10x", "-freduction-depth= 10",
    "-fstrictness", "-fworker-wrapper",
)

class PinnedFlagsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pinned-flags-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old = Path.cwd(); self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain = pure ()\n")

    def test_regression_adapter_and_production_forward(self):
        # Exact pixel-refusal shape: -ffull-laziness beside a link.
        got = adapter.compile_arguments(["-o", "p", "Main.hs", "-ffull-laziness"])
        self.assertIn("-ffull-laziness", got)
        got = argv_mod.production_argv(["-c", "-ffull-laziness", "Main.hs"], self.boot)
        self.assertIn("-ffull-laziness", got)

    def test_positive_all_verbatim_repeated_ordered(self):
        flags = list(ALL_FLAGS)
        got = adapter.compile_arguments(["-o", "p", "Main.hs", *flags, *flags])
        for f in flags:
            self.assertEqual(got.count(f), 2, f)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags + flags)
        got = argv_mod.production_argv(["-c", *flags, "Main.hs"], self.boot)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags)
        got = argv_mod.production_argv([*flags, "Main.hs", "-o", "app.jar"], self.boot)
        self.assertEqual([t for t in got if t in ALL_FLAGS], flags)

    def test_positive_ghcdmain_lists_literals(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        body = src.split("frontendFlag a =", 1)[1].split("#else", 1)[0]
        for f in ALL_FLAGS:
            if f == VALUE_FLAG:
                self.assertIn("reductionDepthFlag", body, f)
            else:
                self.assertIn(f'"{f}"', body, f)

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
