#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""``-ignore-package`` checked pass-through triad (regular lane).

Regression: upstream ``package:T4806`` (``-ignore-package
containers``) and ``package:T4806a`` (``-ignore-package deepseq``)
are ``compile_fail`` rows whose goldens are the pinned frontend's
diagnostics -- the named unit "ignored due to an -ignore-package
flag" (T4806) resp. "unusable because the -ignore-package flag
was used to ignore at least one of its dependencies" (T4806a,
``containers`` through ``deepseq``).  The rows reach the adapter
as regular ``-c`` compiles.  All doors originally refused the
exact pair (adapter: unsupported flag; production door:
``-i``-led refusal), replacing both goldens.

Fix (narrow): the checked pair rides verbatim only on the
regular unified compile lane.  The legacy adapter
``compile_arguments`` is the first gate on the integrated path,
so it forwards the checked pair there (same bare boot-unit gate
as ``-hide-package`` -- no separate ignore helper); the
production door (``production_argv``) and GhcdMain's
``parseMakeOptsFor`` parser admit it only on the compile-only
lane (explicit ``-c``, or the ``-fno-code`` typecheck-only
parser), in argv order, spelled ``-ignore-package`` -- never
reinterpreted as ``-hide-package`` (pinned ``ignoreUnits``
owns the direct/transitive diagnostics).  Link/auto-link
shapes, MHU unit elaboration, the direct and stage doors keep
their original refusals (see the restored rows in
``test_goal0037_mhu_unit_barei_triad.py``).  No ``-fno-code``
gate change in the adapter layer: T4806 arrives as ``-c``, and
the production door owns the lane gate for both lanes.

Positive (+): boot units (``containers``/``deepseq``/``base``/
``stm``/``text``) ride repeated and combined with ``-package`` /
``-hide-package`` / ``-hide-all-packages`` on the ``-c`` and
``-fno-code`` lanes, pair subsequence order preserved at both
Python layers, flag never rewritten; distinct operands give
distinct forwarded argv (cache-key distinctness).  A truncated
``-ignore-packag`` lacks the full pinned ``HasArg`` name, so the
longest-match ``-i`` OptPrefix claims it as a genuine include
path (``gnore-packag``) at both Python layers and in GhcdMain's
generic ``-i`` clauses -- it is not an ``-ignore-package``
spelling and never refuses as one.

Negative (-): unknown or versioned names, renaming suffixes,
glued/``=`` spellings, missing/empty/dash-led/whitespace
operands refuse fail-closed at both layers; the operand never
swallows a following flag/source and is never read as a glued
``-i`` path.  Link-lane and MHU shapes refuse.  Backpack door
unchanged.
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

adapter = _load("adapter_ignorepkg", ROOT / "scripts/ghc_testsuite_compiler_adapter.py")

BOOT = ("containers", "deepseq", "base", "stm", "text")
BAD_VALUES = ("boguspkg", "p", "containers-0.8", "deepseq-1.5", "",
              "-O1", "-package", "gh c", "containers (Data.Map)",
              "Main.hs", "containers\n", "Base", "-containers")
BAD_TOKENS = ("-ignore-packagecontainers", "-ignore-package=containers",
              "--ignore-package", "-ignore-package-containers")

def _subsequence(haystack, needle):
    it = iter(haystack)
    return all(any(tok == want for tok in it) for want in needle)

class IgnorePackageTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="ignorepkg-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old = Path.cwd(); self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain = pure ()\n")
        (self.dir / "Mod.hs").write_text("module Mod where\n")

    def test_regression_upstream_shapes_ride_regular_lane(self):
        # T4806: -ignore-package containers (-c compile_fail row).
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-ignore-package", "containers"])
        self.assertTrue(_subsequence(
            got, ["-ignore-package", "containers"]), got)
        self.assertNotIn("-hide-package", got)
        # T4806a: -ignore-package deepseq.
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-ignore-package", "deepseq"])
        self.assertTrue(_subsequence(
            got, ["-ignore-package", "deepseq"]), got)
        self.assertNotIn("-hide-package", got)
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-ignore-package", "containers"], self.boot)
        self.assertTrue(_subsequence(
            got, ["-ignore-package", "containers"]), got)
        self.assertNotIn("-hide-package", got)
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-ignore-package", "deepseq"], self.boot)
        self.assertTrue(_subsequence(
            got, ["-ignore-package", "deepseq"]), got)
        # The -fno-code typecheck lane rides too, verbatim.
        got = argv_mod.production_argv(
            ["-fno-code", "-ignore-package", "containers", "Main.hs"],
            self.boot)
        self.assertIn("-fno-code", got)
        self.assertTrue(_subsequence(
            got, ["-ignore-package", "containers"]), got)

    def test_positive_boot_units_repeats_and_combination_order(self):
        for unit in BOOT:
            with self.subTest(unit=unit, layer="adapter"):
                got = adapter.compile_arguments(
                    ["-c", "Main.hs", "-ignore-package", unit,
                     "-ignore-package", unit])
                self.assertEqual(got.count(unit), 2)
                self.assertEqual(got.count("-ignore-package"), 2)
            with self.subTest(unit=unit, layer="production"):
                got = argv_mod.production_argv(
                    ["-c", "Main.hs", "-ignore-package", unit], self.boot)
                self.assertTrue(_subsequence(
                    got, ["-ignore-package", unit]), got)
        combo = ["-hide-all-packages", "-package", "containers",
                 "-ignore-package", "containers", "-hide-package",
                 "text", "-ignore-package", "deepseq"]
        self.assertTrue(_subsequence(
            adapter.compile_arguments(["-c", "Main.hs", *combo]), combo))
        self.assertTrue(_subsequence(
            argv_mod.production_argv(["-c", "Main.hs", *combo], self.boot),
            combo))
        # Cache-key/order: distinct operands (ignore vs hide) give
        # distinct forwarded argv; the operand is pair-claimed in
        # unit scans (never a flag position), and the pair is not
        # a production pair-table entry (no MHU expansion there).
        self.assertNotIn("-ignore-package", adapter._PRODUCTION_PAIR_FLAGS)
        self.assertIn("-ignore-package", adapter._UNIT_PAIR_FLAGS)
        self.assertEqual(
            adapter._production_flag_positions(
                ["-ignore-package", "containers", "-c"]),
            ["-ignore-package", "-c"])
        self.assertFalse(adapter._production_link_shape(
            ["-c", "-ignore-package", "containers", "Main.hs"]))
        ignore_argv = adapter.compile_arguments(
            ["-c", "Main.hs", "-ignore-package", "containers"])
        deepseq_argv = adapter.compile_arguments(
            ["-c", "Main.hs", "-ignore-package", "deepseq"])
        hide_argv = adapter.compile_arguments(
            ["-c", "Main.hs", "-hide-package", "containers"])
        self.assertNotEqual(ignore_argv, deepseq_argv)
        self.assertNotEqual(ignore_argv, hide_argv)

    def test_positive_ghcdmain_make_door_only(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        # Exactly one parser clause survives: parseMakeOptsFor.
        self.assertEqual(src.count('"-ignore-package" : rest'), 1)
        make_region = src[src.index("parseMakeOptsFor ::"):]
        self.assertIn('"-ignore-package" : rest', make_region)
        # No blind duplicate helpers: shared trust gate/refusal.
        self.assertNotIn("validIgnorePkgName", src)
        self.assertNotIn("ignoreValueRefusal", src)
        self.assertNotIn("hasIgnorePackageFlag", src)
        self.assertIn('trustValueRefusal "-ignore-package"', src)
        self.assertIn("validTrustPkgName v", make_region)
        # Finish gate: compile-only -c or typecheck-only parser.
        self.assertLess(
            make_region.index("not (mkCompileOnly cfg) && not typecheckOnly"),
            make_region.index('"-ignore-package" : rest'))
        self.assertIn("not (mkCompileOnly cfg) && not typecheckOnly",
                      make_region)
        self.assertIn('"-ignore-package" `elem` ccFrontendFlags (mkCfg cfg)',
                      make_region)
        # Direct/stage doors and reconstruction carry no clause.
        self.assertNotIn('"-ignore-package" : rest',
                         src[src.index("parseCompileOpts ::"):src.index(
                             "parseCompileOpts ::") + 8000])
        self.assertNotIn('"-ignore-package"',
                         src[src.index("extractPkgFlags ::"):src.index(
                             "dropPkgTokens ::")])
        self.assertNotIn('"-ignore-package"',
                         src[src.index("pkgVisPairsOf ::"):src.index(
                             "trustValueRefusal ::")])
        self.assertNotIn('"-ignore-package"', src[src.index(
            "isTargetCompileArgs ::"):src.index(
                "isTargetCompileArgs ::") + 1200])
        self.assertNotIn('stripPrefix "-ignore-package', src)

    def test_positive_truncated_prefix_rides_as_include_dir(self):
        # Regression for the -i swallow: pinned CmdLine.findArg
        # prefers the longest registered match, so only tokens
        # carrying the full "-ignore-package" HasArg name are that
        # flag.  The exact pair reaches its checked branch (bad
        # values/missing operand refuse in the negative tests) and
        # glued/= forms refuse -- never a glued -i path -- while
        # truncated "-ignore-packag" is a genuine -i<dir> include
        # (dir "gnore-packag") at both Python layers.
        self.assertTrue(adapter._is_include_dir("-ignore-packag"))
        self.assertFalse(adapter._is_include_dir("-ignore-package"))
        self.assertFalse(
            adapter._is_include_dir("-ignore-packagecontainers"))
        self.assertFalse(
            adapter._is_include_dir("-ignore-package=containers"))
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-ignore-packag"])
        self.assertIn("-ignore-packag", got)
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-ignore-packag"], self.boot)
        self.assertIn("-ignore-packag", got)
        # GhcdMain generic -i clauses carry the same full-prefix
        # guard ahead of the glued -i branch (make door: exact pair
        # handled by its clause above, glued/= refuse; direct door:
        # every full-prefix token refuses cleanly), so the truncated
        # spelling falls through to the genuine -i handling there.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertEqual(src.count('"-ignore-package" `isPrefixOf` a'), 2)
        make_region = src[src.index("parseMakeOptsFor ::"):]
        self.assertLess(
            make_region.index('"-ignore-package" `isPrefixOf` a'),
            make_region.index('"-i" `isPrefixOf` a && length a > 2'))
        direct_region = src[src.index("parseCompileOpts ::"):src.index(
            "extractEntryOpt ::")]
        self.assertLess(
            direct_region.index('"-ignore-package" `isPrefixOf` a'),
            direct_region.index('stripPrefix "-i" a'))

    def test_positive_pinned_ignore_oracle(self):
        # Independent oracle: the real pinned frontend itself owns
        # the T4806/T4806a wording on its ignoreUnits lane -- the
        # semantics verbatim forwarding must preserve (a hide
        # reinterpretation would say "hidden package" instead).
        sys.path.insert(0, str(Path(__file__).resolve().parent))
        import subprocess
        import _ghc_probe_util as probe
        ghc = probe.resolve_ghc("9.14.1")
        if not ghc:
            self.skipTest("pinned GHC 9.14.1 unavailable")
        (self.dir / "MapMain.hs").write_text(
            "module MapMain where\nimport Data.Map (Map)\n"
            "x :: Map Int Int\nx = undefined\nmain :: IO ()\nmain = pure ()\n")

        def run(flags):
            return subprocess.run([ghc, "-fno-code", *flags, "MapMain.hs"],
                                  cwd=self.dir, timeout=60,
                                  capture_output=True, text=True)

        shown = run([])
        self.assertEqual(shown.returncode, 0, shown.stderr)
        direct = run(["-ignore-package", "containers"])
        self.assertNotEqual(direct.returncode, 0)
        self.assertIn("ignored due to an -ignore-package flag",
                      direct.stderr)
        transitive = run(["-ignore-package", "deepseq"])
        self.assertNotEqual(transitive.returncode, 0)
        self.assertIn("unusable because the -ignore-package flag was "
                      "used to ignore at least one of its dependencies",
                      transitive.stderr)
        self.assertIn("deepseq", transitive.stderr)
        hidden = run(["-hide-package", "containers"])
        self.assertNotEqual(hidden.returncode, 0)
        self.assertIn("hidden package", hidden.stderr)

    def test_negative_values_refuse_both_layers(self):
        for value in BAD_VALUES:
            with self.subTest(value=value, layer="adapter"):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", "Main.hs", "-ignore-package", value])
            with self.subTest(value=value, layer="production"):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(
                        ["-c", "Main.hs", "-ignore-package", value],
                        self.boot)

    def test_negative_shapes_refuse_both_layers(self):
        for tok in BAD_TOKENS:
            with self.subTest(tok=tok, layer="adapter"):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "Main.hs", tok])
            with self.subTest(tok=tok, layer="production"):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(
                        ["-c", "Main.hs", tok], self.boot)
        for layer in ("adapter", "production"):
            with self.subTest(missing=layer):
                if layer == "adapter":
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "Main.hs",
                                                   "-ignore-package"])
                else:
                    with self.assertRaises(ValueError):
                        argv_mod.production_argv(
                            ["-c", "Main.hs", "-ignore-package"], self.boot)
        # A following flag is never eaten as the operand, and a
        # following bare -i is never laundered into an operand.
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "Main.hs", "-ignore-package", "-i", "src"])
        with self.assertRaises(ValueError):
            argv_mod.production_argv(
                ["-c", "Main.hs", "-ignore-package", "-i", "src"], self.boot)

    def test_negative_link_lane_and_mhu_refuse(self):
        # Production lane gate: no explicit -c/-fno-code refuses
        # (plain, --make auto-link and -o link shapes alike).
        for args in (["-ignore-package", "base", "Mod"],
                     ["-ignore-package", "containers", "Main.hs"],
                     ["--make", "-ignore-package", "containers", "Main.hs"],
                     ["-o", "prog", "-ignore-package", "containers",
                      "Main.hs"]):
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(list(args), self.boot)
        # MHU elaboration refuses in the unit file and on the
        # outer argv, even beside an outer -c.
        (self.dir / "unitA").write_text(
            "-ignore-package containers Mod -this-unit-id ua\n")
        with self.assertRaises(adapter.AdapterError):
            adapter._mhu_elaborate(["--make", "-unit", "@unitA"], self.boot)
        with self.assertRaises(adapter.AdapterError):
            adapter._mhu_elaborate(
                ["--make", "-c", "-unit", "@unitA"], self.boot)
        (self.dir / "unitA").write_text("Mod -this-unit-id ua\n")
        with self.assertRaises(adapter.AdapterError):
            adapter._mhu_elaborate(
                ["--make", "-c", "-ignore-package", "containers",
                 "-unit", "@unitA"], self.boot)

    def test_negative_backpack_door_unchanged(self):
        with self.assertRaises(ValueError):
            argv_mod.production_argv(
                ["--backpack", "Recipe.bkp", "-fno-code",
                 "-outputdir", "Recipe.out",
                 "-ignore-package", "containers"], self.boot)

if __name__ == "__main__":
    unittest.main()
