#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 bare-``-i`` triad at the real MHU unit boundary.

Upstream MHU unit (response) files carry pinned-GHC ``OptPrefix``
``-i``: bare ``-i`` resets the import path and never consumes the
next token (``-i -i./a A``, ``-i A``, ``-i c/C.hs``,
``-i -i. -working-dir=th TH``); glued ``-i<pathlist>`` appends its
``splitPathList`` elements in order.  This is handled only in
``_expand_unit_tokens`` -- the unit-file expansion path -- never by
guessing in ``production_argv`` from whether a path exists or from
earlier roots: GHC semantics cannot depend on either.

Regression: in a unit file, ``-i`` claimed the next token as its
directory, eating glued flags and roots; a module root that also
names an existing directory, and a bare ``-i`` after an earlier
root, were eaten the same way.

Positive (+): bare ``-i`` in a unit emits nothing, consumes
nothing, and removes earlier explicit ``-i`` entries of that unit
(glued tokens, path-list elements, nested ``@file`` entries);
glued path-lists split on ``:`` in order (empty element = ``.``),
so ``production_argv`` guards each element under
``-working-dir``.  Outside unit files the driver-private paired
``-i DIR`` contract and its ordered guards are unchanged.

Negative (-): a cleared explicit dir no longer resolves a root; a
glued path-list element missing under ``-working-dir`` refuses;
outside units paired ``-i`` still needs its value and keeps its
guard refusals; the general-lane classifier still refuses bare
``-i``.

Root priority after a reset is pinned ``guessTargetId`` order,
passed privately to ``production_argv`` (never as a synthesized
``-i.`` wire token, which would leak into GhcdMain's dependency
Finder as first-priority search): probe the un-offset cwd file
first, then the post-reset include dirs.  Documented limit, not
parity: GhcdMain still appends ``.`` last to its dependency
discovery dirs, so post-reset *dependency* (non-root) fallback to
the cwd diverges from pinned; no test claims dependency parity.
Behavioural via ``_expand_unit_tokens`` / ``_mhu_elaborate`` (the
real unit boundary) plus minimal outside-unit pins.

Dotted reset roots follow pinned ``guessTargetId`` literally: it
probes the literal ``Sub.A.hs`` spelling in the cwd, never the
slash-converted ``Sub/A.hs`` (that conversion is Finder-only), so a
dotted root with only ``Sub/A.hs`` in the cwd resolves through the
post-reset ``-i`` dirs exactly as pinned.  ``-i``-led unadmitted
flags (pinned HasArg ``-interactive-print``/``-ignore-package``,
NoArg ``-include-pkg-deps``/``-include-cpp-deps``/
``-ignore-dot-ghci``) are those flags under CmdLine longest-match,
never glued ``-i<path>``: the production door refuses them strictly
in every spelling (bare pair, glued, ``=``) instead of swallowing
their operand as an include directory.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402

class MhuUnitBareITest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="mhui-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
    def write(self, rel, text="module X where\n"):
        p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text); return p
    def expand(self, text):
        unit = self.write("unitA", text)
        return adapter._expand_unit_tokens(adapter._unit_file_tokens("@" + str(unit)))
    def elaborate(self, text):
        self.write("unitA", text)
        return adapter._mhu_elaborate(
            ["--make", "-unit", "@unitA"], self.boot)[0]

    # --- regression: exact upstream MHU shapes, unit boundary ---
    def test_regression_bare_i_before_glued_flag(self):
        self.write("a/A.hs")
        self.assertEqual(self.expand("-i -i./a A -this-unit-id ua\n"),
                         ["-i./a", "A", "-this-unit-id", "ua"])
        got = self.elaborate("-i -i./a A -this-unit-id ua\n")
        self.assertIn("-i./a", got); self.assertIn("a/A.hs", got)
        self.assertNotIn("-i", got)

    def test_regression_bare_i_before_module_and_source_roots(self):
        self.write("A.hs"); self.write("c/C.hs")
        self.assertEqual(self.expand("-i A -this-unit-id ua\n"),
                         ["A", "-this-unit-id", "ua"])
        self.assertEqual(self.expand("-i c/C.hs -this-unit-id ua\n"),
                         ["c/C.hs", "-this-unit-id", "ua"])
        self.assertIn("A.hs", self.elaborate("-i A -this-unit-id ua\n"))
        self.assertIn("c/C.hs",
                      self.elaborate("-i c/C.hs -this-unit-id ua\n"))

    def test_regression_bare_i_working_dir_shape(self):
        self.write("th/TH.hs")
        got = self.elaborate("-i -i. -working-dir=th TH -this-unit-id th\n")
        self.assertIn("-i.", got); self.assertIn("-working-dir=th", got)
        self.assertIn("TH.hs", got); self.assertNotIn("-i", got)

    # --- adversarial: no filesystem / prior-root guessing ---
    def test_adversarial_module_and_same_named_directory(self):
        self.write("Mod.hs"); (self.dir / "Mod").mkdir()
        self.assertEqual(self.expand("-i Mod -this-unit-id ua\n"),
                         ["Mod", "-this-unit-id", "ua"])
        self.assertIn("Mod.hs", self.elaborate("-i Mod -this-unit-id ua\n"))

    def test_adversarial_prior_root_then_bare_i(self):
        self.write("left/Mod.hs"); self.write("right/Mod.hs")
        self.write("right/Mod2.hs")
        text = "-ileft Mod -i -iright Mod2 -this-unit-id ua\n"
        self.assertEqual(self.expand(text),
                         ["Mod", "-iright", "Mod2", "-this-unit-id", "ua"])
        got = self.elaborate(text)
        self.assertNotIn("-ileft", got); self.assertIn("-iright", got)
        self.assertIn("right/Mod.hs", got); self.assertIn("right/Mod2.hs", got)

    # --- positive ---
    def test_positive_reset_removes_earlier_path_list_and_nested(self):
        self.write("right/Mod.hs")
        self.assertEqual(self.expand("-ia:b -i -iright Mod -this-unit-id ua\n"),
                         ["-iright", "Mod", "-this-unit-id", "ua"])
        self.write("inner", "-i -iright Mod -this-unit-id ua\n")
        self.assertEqual(self.expand("-ileft @inner\n"),
                         ["-iright", "Mod", "-this-unit-id", "ua"])

    def test_positive_glued_path_list_order_and_empty_element(self):
        self.write("a/OnlyA.hs"); self.write("b/OnlyB.hs")
        text = "-ia:b OnlyA OnlyB -this-unit-id ua\n"
        self.assertEqual(self.expand(text),
                         ["-ia", "-ib", "OnlyA", "OnlyB",
                          "-this-unit-id", "ua"])
        self.assertEqual(adapter._expand_unit_tokens(["-i:a", "M"]),
                         ["-i.", "-ia", "M"])
        got = self.elaborate(text)
        self.assertIn("a/OnlyA.hs", got); self.assertIn("b/OnlyB.hs", got)

    def test_positive_glued_path_list_under_working_dir(self):
        self.write("th/lib/Mod.hs"); self.write("th/lib2/Mod2.hs")
        got = self.elaborate(
            "-ilib:lib2 -working-dir th Mod Mod2 -this-unit-id ua\n")
        self.assertIn("-ilib", got); self.assertIn("-ilib2", got)
        self.assertIn("lib/Mod.hs", got); self.assertIn("lib2/Mod2.hs", got)

    def test_positive_reset_keeps_default_cwd_search_limit(self):
        # Reset removes the explicit -ileft; the production door's
        # implicit "." fallback remains, so the cwd root resolves.
        # This pins the documented limit -- not GHC default-clear.
        self.write("left/Mod.hs"); self.write("Mod.hs")
        got = self.elaborate("-ileft -i Mod -this-unit-id ua\n")
        self.assertNotIn("-ileft", got); self.assertIn("Mod.hs", got)
        self.assertNotIn("left/Mod.hs", got)

    def test_positive_outside_units_paired_contract_kept(self):
        self.write("src/Foo.hs")
        got = argv_mod.production_argv(["-i", "src", "-c", "Foo"], self.boot)
        self.assertEqual(got[5:], ["-i", "src", "-c", "src/Foo.hs"])

    # --- negative ---
    def test_negative_cleared_explicit_dir_no_longer_resolves(self):
        self.write("left/Mod.hs")
        with self.assertRaises(adapter.AdapterError):
            self.elaborate("-ileft -i Mod -this-unit-id ua\n")

    def test_negative_glued_path_list_missing_element_under_wd(self):
        self.write("th/lib/Mod.hs")
        with self.assertRaises(adapter.AdapterError):
            self.elaborate("-ilib:nosuch -working-dir th Mod -this-unit-id ua\n")

    def test_negative_outside_units_paired_guards_unchanged(self):
        self.write("src/src.hs")
        for args in (["-c", "-i"],
                     ["-c", "src.hs", "-working-dir", "src",
                      "-i", "nosuchdir"],
                     ["-c", "src.hs", "-working-dir", "src",
                      "-i", "../src.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                argv_mod.production_argv(list(args), self.boot)

    # --- regression: cwd-first root only after a unit reset ---
    def test_regression_reset_root_prefers_cwd_without_synth_i_dot(self):
        self.write("A.hs"); self.write("a/A.hs")
        got = self.elaborate("-i -i./a A -this-unit-id ua\n")
        # Pinned guessTargetId: ./A.hs in the process cwd wins over
        # the post-reset -i./a Finder search; no synthetic -i. token
        # may reach GhcdMain (it would re-prioritise Dep lookup).
        self.assertIn("A.hs", got); self.assertNotIn("a/A.hs", got)
        self.assertNotIn("-i.", got); self.assertIn("-i./a", got)

    def test_regression_reset_root_wd_lib_first_no_cwd_offset(self):
        # -working-dir=th: pinned guess misses ./TH.hs in the process
        # cwd (absent), so the wd-offset Finder pick th/lib/TH.hs
        # wins; a synthesized -i. would wrongly pick th/TH.hs.
        self.write("th/TH.hs"); self.write("th/lib/TH.hs")
        got = self.elaborate("-i -ilib -working-dir th TH -this-unit-id th\n")
        self.assertIn("lib/TH.hs", got); self.assertNotIn("TH.hs", got)
        self.assertNotIn("-i.", got)

    def test_positive_nested_reset_propagates_cwd_first(self):
        self.write("Mod.hs"); self.write("right/Mod.hs")
        self.write("inner", "-i -iright Mod -this-unit-id ua\n")
        self.assertIn("Mod.hs", self.elaborate("@inner\n"))
        marked, had = adapter._expand_unit_tokens_marked(
            adapter._unit_file_tokens("@inner"))
        self.assertTrue(had); self.assertNotIn("-i.", marked)

    def test_positive_no_reset_root_order_unchanged(self):
        self.write("Mod.hs"); self.write("a/Mod.hs")
        got = self.elaborate("-i./a Mod -this-unit-id ua\n")
        self.assertIn("a/Mod.hs", got); self.assertNotIn("Mod.hs", got)

    def test_positive_i_led_flags_not_swallowed_by_expand(self):
        # HasArg -interactive-print/-ignore-package claim the next
        # token even when it is -i (no reset laundering); glued/=
        # forms ride single and are never split as -i<path>.
        self.assertEqual(
            self.expand("-ileft -interactive-print -i Mod -this-unit-id ua\n"),
            ["-ileft", "-interactive-print", "-i", "Mod",
             "-this-unit-id", "ua"])
        self.assertEqual(
            adapter._expand_unit_tokens(
                ["-interactive-print=Foo", "-ignore-package=base", "M"]),
            ["-interactive-print=Foo", "-ignore-package=base", "M"])
        # NoArg -include-pkg-deps/-ignore-dot-ghci claim nothing: a
        # following bare -i is a genuine reset, and the flags
        # themselves survive a preceding bare -i.
        self.assertEqual(
            self.expand("-ileft -include-pkg-deps -i -iright Mod\n"),
            ["-include-pkg-deps", "-iright", "Mod"])
        self.assertEqual(self.expand("-i -ignore-dot-ghci Mod\n"),
                         ["-ignore-dot-ghci", "Mod"])
        self.assertEqual(self.expand("-i -include-pkg-deps Mod\n"),
                         ["-include-pkg-deps", "Mod"])

    def test_positive_strip_pair_operand_is_not_a_reset(self):
        # -optc is stripped downstream but claims its operand in
        # pinned GHC: `-optc -i` is no reset, so -ileft survives
        # and Mod still resolves through it end to end.
        self.write("left/Mod.hs")
        self.assertEqual(
            self.expand("-ileft -optc -i Mod -this-unit-id ua\n"),
            ["-ileft", "-optc", "-i", "Mod", "-this-unit-id", "ua"])
        got = self.elaborate("-ileft -optc -i Mod -this-unit-id ua\n")
        self.assertIn("left/Mod.hs", got); self.assertNotIn("-i", got)

    def test_negative_cwd_first_symlink_escape_under_wd(self):
        outside = self.dir.parent / (self.dir.name + "-outside.hs")
        outside.write_text("module Mod where\n")
        self.addCleanup(outside.unlink, missing_ok=True)
        self.write("th/.keep")
        link = self.dir / "Mod.hs"; link.symlink_to(outside)
        with self.assertRaises(ValueError):
            argv_mod._resolve_module_root("Mod", [], "th", cwd_first=True)
        # Without the reset flag the cwd probe is not consulted and
        # the wd-offset search simply misses (no escape accepted).
        self.assertIsNone(
            argv_mod._resolve_module_root("Mod", [], "th"))

    # --- regression: dotted cwd-first probe is the literal spelling ---
    def test_regression_dotted_reset_root_uses_finder_not_slash_cwd(self):
        # Pinned guessTargetId probes literal ./Sub.A.hs (absent), so
        # Finder order over post-reset dirs picks lib/Sub/A.hs -- the
        # slash-converted cwd file Sub/A.hs must not win the probe.
        self.write("Sub/A.hs"); self.write("lib/Sub/A.hs")
        got = self.elaborate("-i -ilib Sub.A -this-unit-id ua\n")
        self.assertIn("lib/Sub/A.hs", got); self.assertNotIn("Sub/A.hs", got)

    def test_regression_dotted_reset_root_wd_uses_finder(self):
        # Under -working-dir th with only th/lib/Sub/A.hs present,
        # pinned compiles th/lib/Sub/A.hs (spelled lib/Sub/A.hs here,
        # offset once by GhcdMain); the slash-cwd probe wrongly
        # refused th/Sub/A.hs.
        self.write("Sub/A.hs"); self.write("th/lib/Sub/A.hs")
        got = self.elaborate("-i -ilib -working-dir th Sub.A -this-unit-id ua\n")
        self.assertIn("lib/Sub/A.hs", got); self.assertNotIn("Sub/A.hs", got)

    def test_positive_dotted_reset_root_literal_cwd_hit(self):
        # The literal dotted file exists: pinned guessTargetId hits
        # it before any Finder search, ahead of lib/Sub/A.hs.
        self.write("Sub.A.hs"); self.write("lib/Sub/A.hs")
        got = self.elaborate("-i -ilib Sub.A -this-unit-id ua\n")
        self.assertIn("Sub.A.hs", got); self.assertNotIn("lib/Sub/A.hs", got)
        self.assertEqual(
            argv_mod._resolve_module_root("Sub.A", ["lib"], None,
                                          cwd_first=True), "Sub.A.hs")

    def test_positive_reset_root_wd_cwd_present_unoffset_spelling(self):
        # cwd hit under -working-dir: the un-offset stem spelling
        # rides preserved (GhcdMain offsets exactly once to th/A.hs,
        # the pinned pick over th/lib/A.hs).
        self.write("A.hs"); self.write("th/A.hs"); self.write("th/lib/A.hs")
        got = self.elaborate("-i -ilib -working-dir th A -this-unit-id ua\n")
        self.assertIn("A.hs", got); self.assertNotIn("lib/A.hs", got)

    # --- -i-led unadmitted flags: classification + strict refusal ---
    def test_positive_unlisted_hasarg_operands_claimed_in_expand(self):
        # Pinned HasArg -package-env/-fplugin-opt/-H claim the next
        # token even when it is a literal -i (no reset laundering);
        # an empty =-form of a HasArg claims it too (CmdLine
        # rest_no_eq empty -> separate argument).
        for flag in ("-package-env", "-fplugin-opt", "-H"):
            with self.subTest(flag=flag):
                toks = ["-ileft", flag, "-i", "Mod"]
                self.assertEqual(adapter._expand_unit_tokens(toks), toks)
                _, had = adapter._expand_unit_tokens_marked(list(toks))
                self.assertFalse(had)
        toks = ["-ileft", "-interactive-print=", "-i", "Mod"]
        self.assertEqual(adapter._expand_unit_tokens(toks), toks)
        _, had = adapter._expand_unit_tokens_marked(list(toks))
        self.assertFalse(had)
        # The inert strip claims unit pairs likewise: -optc as an
        # operand is never stripped/re-paired downstream.
        self.assertEqual(
            adapter._production_strip_inert(
                ["-ileft", "-ignore-package", "-optc", "-i", "Mod"]),
            ["-ileft", "-ignore-package", "-optc", "-i", "Mod"])

    def test_negative_i_led_unadmitted_flags_refuse_elaborate(self):
        self.write("left/Mod.hs"); self.write("Other.hs")
        self.write("Mod.hs"); self.write("right/Mod.hs")
        self.write("th/right/Mod.hs")
        for text in (
            "-ileft -interactive-print -i Mod Other.hs -this-unit-id ua\n",
            "-ileft -interactive-print= -i Mod Other.hs -this-unit-id ua\n",
            "-interactive-print=Foo Mod -this-unit-id ua\n",
            "-ileft -ignore-package base Mod Other.hs -this-unit-id ua\n",
            "-ileft -ignore-package -i Mod Other.hs -this-unit-id ua\n",
            "-ileft -include-pkg-deps -i -iright Mod -this-unit-id ua\n",
            "-i -include-pkg-deps -iright -working-dir th Mod -this-unit-id ua\n",
            "-i -ignore-dot-ghci Mod Other.hs -this-unit-id ua\n",
            "-ileft -package-env -i Mod -this-unit-id ua\n",
            "-ileft -fplugin-opt -i Mod -this-unit-id ua\n",
            "-ileft -H -i Mod -this-unit-id ua\n",
        ):
            with self.subTest(text=text), self.assertRaises(
                    adapter.AdapterError):
                self.elaborate(text)

    def test_negative_i_led_unadmitted_flags_refuse_production_direct(self):
        self.write("Mod.hs"); self.write("Other.hs")
        for args in (["-interactive-print", "-i", "Mod", "Other.hs"],
                     ["-interactive-print=Foo", "Mod"],
                     ["-interactive-print=", "Mod"],
                     ["-ignore-package", "base", "Mod"],
                     ["-ignore-package=base", "Mod"],
                     ["-include-pkg-deps", "Mod"],
                     ["-include-cpp-deps", "Mod"],
                     ["-ignore-dot-ghci", "Mod"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                argv_mod.production_argv(list(args), self.boot)

    def test_positive_genuine_glued_i_path_still_resolves(self):
        self.write("lib/Mod.hs")
        got = argv_mod.production_argv(["-ilib", "-c", "Mod"], self.boot)
        self.assertIn("-ilib", got); self.assertIn("lib/Mod.hs", got)
        got = argv_mod.production_argv(["-i", "lib", "-c", "Mod"], self.boot)
        self.assertIn("lib/Mod.hs", got)

    def test_negative_general_lane_bare_i_unchanged(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-c", "M.hs", "-i"])

if __name__ == "__main__":
    unittest.main()
