#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""``-hide-package`` checked pass-through triad.

Regression: upstream ``package07e``/``package08e``/``T22884`` carry
``-hide-package ghc`` / ``-hide-package text`` (compile_fail rows
whose goldens are the pinned frontend's hidden-package errors);
all three doors refused the exact pair, replacing the golden.

Fix: the space pair with a bare boot-allowlisted unit rides
verbatim and in argv order through the adapter and the production
``--make`` door, and on both GhcdMain compile doors records into
``ccFrontendFlags``. Follow-up order fix: ``-package`` pairs ride
the same ordered frontend lane (``ccPackages`` stays the
validation / ``PkgCfg`` record only and is no longer an emission
lane), and the ``extractPkgFlags`` prefix lane records
``-package``/``-hide-package`` pairs interleaved in argv order
for ``withPkgCfg`` to prepend -- so hide-then-show re-exposes
and show-then-hide hides on both doors, for every alternating
repeat. No shared public type changes.

Positive (+): boot units (``ghc``/``text``/``base``/``stm``) ride
repeated and combined with ``-package`` / ``-hide-all-packages``,
pair subsequence order preserved at both Python layers.

Negative (-): unknown or versioned names, renaming suffixes,
glued/``=``-joined spellings, missing/empty/dash-led/whitespace
operands all refuse fail-closed at both layers; the operand never
swallows a following flag or source. ``-hide-package`` stays
refused on the Backpack production door.

Trust-order follow-up: ``-trust``/``-distrust`` also expose their
package (pinned ``trustPackage``/``distrustPackage``), so on the
direct ``--target`` door the extracted show/hide lane must not be
prepended ahead of trust pairs parsed later -- trust pairs (space
and ``=`` forms) and the ``-fpackage-trust`` /
``-distrust-all-packages`` toggles ride the same ordered lane in
``extractPkgFlags`` (target door only; the stage door keeps
refusing trust tokens exactly as before). The ``--make`` door
already scans every pair into the one ordered lane.

Serialized-input follow-up: on serialized-only stage inputs
(``--from-mstg -`` stdin, strict ``.bmstg`` files, or any
serialized path in ``loadInputsWith``) a ``-hide-package`` pair
would be silently dropped, because no pinned capture consumes
it -- it refuses there instead, mirroring ``-this-unit-id``.
Real ``.hs`` pipe inputs keep the pair in argv order. Only the
new flag refuses; ``-package``/``-hide-all-packages`` keep their
pre-existing serialized-input behaviour unchanged.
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

adapter = _load("adapter_hidepkg", ROOT / "scripts/ghc_testsuite_compiler_adapter.py")

BOOT = ("ghc", "text", "base", "stm", "containers")
BAD_VALUES = ("boguspkg", "p", "ghc-9.14", "containers-0.8", "",
              "-O1", "-package", "gh c", "ghc (Data.Map)", "Main.hs",
              "ghc\n", "Base", "-ghc")
BAD_TOKENS = ("-hide-packageghc", "-hide-package=ghc",
              "--hide-package", "-hide-packag", "-hide-package-text")

def _subsequence(haystack, needle):
    it = iter(haystack)
    return all(any(tok == want for tok in it) for want in needle)

class HidePackageTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="hidepkg-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old = Path.cwd(); self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain = pure ()\n")

    def test_regression_upstream_shapes_ride(self):
        # package07e: -package ghc (renaming) then -hide-package ghc.
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-package", "ghc", "-hide-package", "ghc"])
        self.assertTrue(_subsequence(
            got, ["-package", "ghc", "-hide-package", "ghc"]), got)
        # package08e: renaming -package then hide; T22884: hide text.
        got = adapter.compile_arguments(
            ["-c", "Main.hs", "-hide-package", "text"])
        self.assertTrue(_subsequence(got, ["-hide-package", "text"]), got)
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-package", "ghc", "-hide-package", "ghc"],
            self.boot)
        self.assertTrue(_subsequence(
            got, ["-package", "ghc", "-hide-package", "ghc"]), got)
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-hide-package", "text"], self.boot)
        self.assertTrue(_subsequence(got, ["-hide-package", "text"]), got)

    def test_positive_boot_units_repeats_and_combination_order(self):
        for unit in BOOT:
            with self.subTest(unit=unit, layer="adapter"):
                got = adapter.compile_arguments(
                    ["-c", "Main.hs", "-hide-package", unit,
                     "-hide-package", unit])
                self.assertEqual(got.count(unit), 2)
            with self.subTest(unit=unit, layer="production"):
                got = argv_mod.production_argv(
                    ["-c", "Main.hs", "-hide-package", unit], self.boot)
                self.assertTrue(_subsequence(
                    got, ["-hide-package", unit]), got)
        combo = ["-hide-all-packages", "-package", "ghc",
                 "-hide-package", "ghc", "-package", "text",
                 "-hide-package", "text"]
        self.assertTrue(_subsequence(
            adapter.compile_arguments(["-c", "Main.hs", *combo]), combo))
        self.assertTrue(_subsequence(
            argv_mod.production_argv(["-c", "Main.hs", *combo], self.boot),
            combo))

    def test_positive_ghcdmain_doors_and_reconstruction_order(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        # Both compile doors (parseCompileOpts + make door) claim the pair.
        self.assertGreaterEqual(src.count('"-hide-package" : rest'), 2)
        self.assertIn("validHidePkgName", src)
        self.assertGreaterEqual(src.count('["-hide-package", v]'), 2)
        self.assertNotIn('stripPrefix "-hide-package', src)
        # Order fix: -package pairs ride the same ordered frontend lane
        # on both doors (pair and = forms), so pinned GHC consumes
        # show/hide pairs exactly in user argv order.
        self.assertIn('ccFrontendFlags c ++ ["-package", v]', src)
        self.assertGreaterEqual(src.count("addPackage"), 5)
        # Session reconstruction must not emit a separate ccPackages lane
        # ahead of the frontend flags (that lane made every hide win,
        # even after a later -package re-show).
        region = src[src.index("capturePinnedSources mode"):src.index(
            "captureWith mode onLoadFailure")]
        self.assertNotIn("ccPackages", region)
        self.assertIn("pkgFlags ++ ccFrontendFlags cfg", region)
        # The extractPkgFlags prefix lane interleaves both pair kinds in
        # argv order, and withPkgCfg prepends that lane, so the direct
        # (--target) door keeps hide/show order across extraction too.
        self.assertIn("pkgVisFlags", src)
        self.assertIn('"-hide-package" : rest', src[src.index(
            "extractPkgFlags ::"):src.index("dropPkgTokens ::")])
        self.assertIn("pkgVisFlags pref ++ ccFrontendFlags cfg", src)
        # Dispatch drops a leading hide pair like a leading package pair.
        self.assertIn('a == "-hide-package"', src)

    def _door_final_visibility(self, pairs, unit="text"):
        # Pairs arrive at pinned GHC in user order (structural asserts
        # above); the last show/hide pair for the unit wins.
        visible = None
        for flag, value in pairs:
            if value == unit:
                visible = flag == "-package"
        return visible

    def test_regression_hide_then_show_vs_show_then_hide_door(self):
        # Before the order fix both sequences reconstructed as
        # [-package text, -hide-package text] (hidden either way).
        hide_then_show = [("-hide-package", "text"), ("-package", "text")]
        show_then_hide = [("-package", "text"), ("-hide-package", "text")]
        self.assertTrue(self._door_final_visibility(hide_then_show))
        self.assertFalse(self._door_final_visibility(show_then_hide))
        # The GhcdMain door structure behind the simulation: both pair
        # kinds append to ccFrontendFlags in scan order on both doors.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertGreaterEqual(src.count('["-package", v]'), 1)
        self.assertGreaterEqual(src.count('["-hide-package", v]'), 2)
        region = src[src.index("capturePinnedSources mode"):src.index(
            "captureWith mode onLoadFailure")]
        self.assertNotIn("ccPackages", region)

    def test_positive_alternating_repeats_preserve_final_visibility(self):
        cases = [
            ([("-package", "text")] * 3, True),
            ([("-hide-package", "text")] * 3, False),
            ([("-package", "text"), ("-hide-package", "text"),
              ("-package", "text")], True),
            ([("-hide-package", "text"), ("-package", "text"),
              ("-hide-package", "text")], False),
            ([("-hide-package", "text"), ("-package", "ghc"),
              ("-package", "text"), ("-hide-package", "ghc")], True),
            ([("-package", "text"), ("-hide-package", "text"),
              ("-hide-package", "text"), ("-package", "text")], True),
        ]
        for pairs, expected in cases:
            with self.subTest(pairs=pairs):
                self.assertEqual(
                    self._door_final_visibility(pairs), expected)

    @staticmethod
    def _visibility_after_trust(pairs, unit="text"):
        # Pinned semantics: -package, -trust and -distrust each
        # expose the named unit; -hide-package hides it. The last
        # visibility-affecting pair for the unit wins.
        visible = None
        for flag, value in pairs:
            if value == unit:
                visible = flag != "-hide-package"
        return visible

    def test_regression_target_door_trust_vs_hide_order(self):
        # Before the fix the --target door reconstructed
        # [hide..., trust...] (extracted lane prepended), so
        # trust-then-hide wrongly stayed visible and
        # hide-then-trust wrongly hid.
        cases = [
            ([("-trust", "text"), ("-hide-package", "text")], False),
            ([("-hide-package", "text"), ("-trust", "text")], True),
            ([("-distrust", "text"), ("-hide-package", "text")], False),
            ([("-hide-package", "text"), ("-distrust", "text")], True),
            ([("-trust", "text"), ("-hide-package", "text"),
              ("-package", "text")], True),
            ([("-hide-package", "text"), ("-trust", "text"),
              ("-hide-package", "text")], False),
            ([("-package", "text"), ("-distrust", "text"),
              ("-hide-package", "text")], False),
        ]
        for pairs, expected in cases:
            with self.subTest(pairs=pairs):
                self.assertEqual(
                    self._visibility_after_trust(pairs), expected)
        # Door structure: the --target door extracts trust tokens
        # into the same ordered lane (pair, = and toggle forms);
        # the stage door keeps the trust-free extraction.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        target_region = src[src.index("targetCompileMain ::"):src.index(
            "writeFileChecked ::")]
        self.assertIn("extractPkgFlagsMode True", target_region)
        extract_region = src[src.index("extractPkgFlagsMode ::"):src.index(
            "dropPkgTokens ::")]
        for needle in ('"-trust"', '"-distrust"', '"-trust="',
                       '"-distrust="', '"-fpackage-trust"',
                       '"-distrust-all-packages"'):
            with self.subTest(extract=needle):
                self.assertIn(needle, extract_region)
        self.assertIn("validTrustPkgName", extract_region)
        self.assertIn("pkgVisFlags pref ++ ccFrontendFlags cfg", src)
        stage_region = src[src.index("stagePipeMain ::"):src.index(
            "serveDaemon ::")]
        self.assertNotIn("extractPkgFlagsMode True", stage_region)

    def test_positive_make_door_trust_hide_single_lane(self):
        # The --make door is a single scan: show, hide and trust
        # pairs all append to ccFrontendFlags in argv order, and
        # session reconstruction emits that lane once, in order.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        make_region = src[src.index("parseMakeOptsFor typecheckOnly"):src.index(
            "makeMain ::")]
        self.assertGreaterEqual(make_region.count('["-hide-package", v]'), 1)
        self.assertGreaterEqual(make_region.count('["-trust", v]'), 1)
        self.assertGreaterEqual(make_region.count('["-distrust", v]'), 1)
        self.assertIn("addPackage", make_region)
        compile_region = src[src.index("parseCompileOpts = go"):src.index(
            "parseCompileOpts = go") + 8000]
        self.assertGreaterEqual(compile_region.count('["-trust", v]'), 1)
        self.assertGreaterEqual(compile_region.count('["-distrust", v]'), 1)
        region = src[src.index("capturePinnedSources mode"):src.index(
            "captureWith mode onLoadFailure")]
        self.assertIn("pkgFlags ++ ccFrontendFlags cfg", region)

    def test_positive_trust_hide_order_python_layers(self):
        for combo in (
            ["-trust", "text", "-hide-package", "text"],
            ["-hide-package", "text", "-trust", "text"],
            ["-distrust", "text", "-hide-package", "text",
             "-trust", "text"],
        ):
            with self.subTest(combo=combo, layer="adapter"):
                self.assertTrue(_subsequence(
                    adapter.compile_arguments(["-c", "Main.hs", *combo]),
                    combo))
            with self.subTest(combo=combo, layer="production"):
                self.assertTrue(_subsequence(
                    argv_mod.production_argv(
                        ["-c", "Main.hs", *combo], self.boot), combo))

    def test_regression_serialized_inputs_refuse_hide_package(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        # loadInputsWith: refusal when any input is not a Haskell
        # source (mirrors the -this-unit-id guard beside it).
        load_region = src[src.index("loadInputsWith onLoadFailure"):src.index(
            "eitherOrRefuse ::")]
        self.assertIn("hasHidePackageFlag", load_region)
        self.assertIn("any (not . isHsInput) paths", load_region)
        self.assertIn(
            "-hide-package needs Haskell sources (serialized inputs "
            "carry their own package selection)", load_region)
        self.assertIn("ccThisUnitId cfg /= Nothing", load_region)
        # stagePipeMain: the stdin / strict-bmstg branches bypass
        # loadInputsWith, so the same refusal stands there too,
        # before any module is loaded.
        stage_region = src[src.index("stagePipeMain ::"):src.index(
            "serveDaemon ::")]
        self.assertIn("hasHidePackageFlag (pkgVisFlags pkgCfg)",
                      stage_region)
        self.assertIn("spoFromMstgStdout spo", stage_region)
        self.assertLess(
            stage_region.index("-hide-package needs Haskell sources"),
            stage_region.index("loadInputs inputCfg paths prof"))

    def test_positive_haskell_pipe_inputs_keep_hide_package(self):
        # Real source pipes are untouched: the refusal requires a
        # serialized input, and .hs groups still go to capture.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        load_region = src[src.index("loadInputsWith onLoadFailure"):src.index(
            "eitherOrRefuse ::")]
        self.assertIn("captureSourcesWith onLoadFailure cfg run",
                      load_region)
        helper = src[src.index("hasHidePackageFlag ::"):src.index(
            "hasHidePackageFlag ::") + 300]
        self.assertIn('"-hide-package" `elem`', helper)

    def test_negative_serialized_refusal_is_hide_only(self):
        # Old flags keep their pre-existing serialized behaviour:
        # the new refusal names only -hide-package, never
        # -package or -hide-all-packages.
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        helper = src[src.index("hasHidePackageFlag ::"):src.index(
            "hasHidePackageFlag ::") + 300]
        self.assertNotIn('"-package"', helper)
        self.assertNotIn("-hide-all-packages", helper)
        load_region = src[src.index("loadInputsWith onLoadFailure"):src.index(
            "eitherOrRefuse ::")]
        guard_line = [ln for ln in load_region.splitlines()
                      if "hasHidePackageFlag" in ln]
        self.assertTrue(guard_line)
        self.assertNotIn('"-package"', "".join(guard_line))

    def test_positive_pinned_final_visibility_oracle(self):
        # Independent oracle: the real pinned frontend itself applies
        # show/hide pairs in argv order, final pair winning. This is
        # the semantics the GhcdMain reconstruction must preserve.
        sys.path.insert(0, str(Path(__file__).resolve().parent))
        import subprocess
        import _ghc_probe_util as probe
        ghc = probe.resolve_ghc("9.14.1")
        if not ghc:
            self.skipTest("pinned GHC 9.14.1 unavailable")
        (self.dir / "TextMain.hs").write_text(
            "module TextMain where\nimport Data.Text (Text)\n"
            "x :: Text\nx = undefined\nmain :: IO ()\nmain = pure ()\n")

        def run(pairs):
            argv = [ghc, "-fno-code"]
            for flag, value in pairs:
                argv += [flag, value]
            argv.append("TextMain.hs")
            return subprocess.run(argv, cwd=self.dir, timeout=60,
                                  capture_output=True, text=True)

        shown = run([("-hide-package", "text"), ("-package", "text")])
        self.assertEqual(shown.returncode, 0, shown.stderr)
        hidden = run([("-package", "text"), ("-hide-package", "text")])
        self.assertNotEqual(hidden.returncode, 0)
        self.assertIn("hidden package", hidden.stderr)
        reshown = run([("-hide-package", "text"), ("-package", "text"),
                       ("-hide-package", "text"), ("-package", "text")])
        self.assertEqual(reshown.returncode, 0, reshown.stderr)
        # Trust pairs expose too: a later hide wins over an
        # earlier trust/distrust, and a later trust/distrust
        # re-exposes after a hide (the interleavings the --target
        # door previously inverted).
        trust_then_hide = run([("-trust", "text"),
                               ("-hide-package", "text")])
        self.assertNotEqual(trust_then_hide.returncode, 0)
        self.assertIn("hidden package", trust_then_hide.stderr)
        hide_then_trust = run([("-hide-package", "text"),
                               ("-trust", "text")])
        self.assertEqual(hide_then_trust.returncode, 0, hide_then_trust.stderr)
        hide_then_distrust = run([("-hide-package", "text"),
                                  ("-distrust", "text")])
        self.assertEqual(hide_then_distrust.returncode, 0,
                         hide_then_distrust.stderr)

    def test_negative_values_refuse_both_layers(self):
        for value in BAD_VALUES:
            with self.subTest(value=value, layer="adapter"):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", "Main.hs", "-hide-package", value])
            with self.subTest(value=value, layer="production"):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(
                        ["-c", "Main.hs", "-hide-package", value], self.boot)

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
                                                   "-hide-package"])
                else:
                    with self.assertRaises(ValueError):
                        argv_mod.production_argv(
                            ["-c", "Main.hs", "-hide-package"], self.boot)

    def test_negative_backpack_door_unchanged(self):
        with self.assertRaises(ValueError):
            argv_mod.production_argv(
                ["--backpack", "Recipe.bkp", "-fno-code",
                 "-outputdir", "Recipe.out",
                 "-hide-package", "ghc"], self.boot)

if __name__ == "__main__":
    unittest.main()
