#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""bkpreex10 LANGUAGE-pragma gate on the Backpack typecheck-only door."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
def tc_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", stem + ".out"]
def concrete_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-outputdir", stem + ".out"]
def rep_poly_root():
    return Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/rep-poly"
def live_paths():
    root = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/backpack/reexport"
    return os.getenv("GHC_JVM_EXE_GHC", ""), os.getenv("GHC_JVM_PRODUCTION_BOOT_JAR", ""), root
def native_session_src():
    return (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
def backpack_capture_src():
    return (ROOT / "native-hs/ghcd/GHC/Driver/BackpackCapture.hs").read_text()
def should_compile_root():
    return Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/backpack/should_compile"
class Bkp212UnitTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="bkp212-"); self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot-archive.jar"; self.boot.write_bytes(b"jar")
    def test_regression_bkpreex10_production_shape(self):
        # Exact upstream bkpreex10 argv shape (way normal, adapter -O0).
        shape = tc_shape("bkpreex10")
        self.assertEqual(adapter.compile_arguments(list(shape), backpack_typecheck_lane=True), shape)
        self.assertEqual(argv_mod.production_argv(shape, self.boot),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "bkpreex10.bkp",
                          "-outputdir", "bkpreex10.out", "-fno-code", "-O0",
                          *ALWAYS, "-fwrite-interface"])
    def test_positive_allowlist_exact_reviewed_tokens(self):
        src = native_session_src()
        block = src.split("backpackAllowedPragmaOptions =\n", 1)[1].split("]", 1)[0]
        self.assertIn('"-XConstraintKinds"', block)
        self.assertIn("backpackPragmaOptionsAllowed (map unLoc srcOpts)", src)
        self.assertIn("getOptionsFromFile", src)  # pinned parser, no text scan
        for bad in ('"-XTemplateHaskell"', '"-XQuasiQuotes"', '"-XCApiFFI"',
                    '"-XMagicHash"', '"-XCPP"', '"-fobject-code"', '"-fplugin'):
            with self.subTest(bad=bad):
                self.assertNotIn(bad, block)
    def test_positive_gate_runs_before_plugin_init(self):
        seg = native_session_src().split("backpackSession ::", 1)[1]
        self.assertLess(seg.index("backpackPragmaOptionsAllowed (map unLoc srcOpts)"),
                        seg.index("initializeSessionPlugins"))
    def test_regression_concrete_session_uses_concrete_gates_before_plugins(self):
        # Failing-first: RepPolyBackpack2 (concrete) was refused with
        # "flag-bearing pragmas" because the concrete door shared the
        # typecheck-only pragma/effective gates.
        src = native_session_src()
        seg = src.split("backpackCompileSession ::", 1)[1].split("validBkpRecipe ::", 1)[0]
        self.assertIn("backpackConcretePragmaOptionsAllowed (map unLoc srcOpts)", seg)
        self.assertIn("backpackConcreteEffectiveDefects df0 df3", seg)
        self.assertIn("backpackConcreteEffectiveDefects df0 dfEff", seg)
        self.assertNotIn("backpackPragmaOptionsAllowed (map unLoc srcOpts)", seg)
        self.assertNotIn("backpackEffectiveDefects df0 df3", seg)
        self.assertLess(seg.index("backpackConcretePragmaOptionsAllowed (map unLoc srcOpts)"),
                        seg.index("initializeSessionPlugins"))
        self.assertLess(seg.index("backpackConcreteEffectiveDefects df0 dfEff"),
                        seg.index("initializeSessionPlugins"))
        self.assertLess(seg.index("backpackConcreteEffectiveDefects df0 dfEff"),
                        seg.index("doBackpack [recipe]"))
    def test_positive_concrete_allowlist_adds_exactly_four_syntax_extensions(self):
        src = native_session_src()
        block = src.split("backpackConcreteAllowedPragmaOptions =", 1)[1].split("]", 1)[0]
        self.assertIn("backpackAllowedPragmaOptions", block)
        self.assertIn('"-XMagicHash"', block)
        self.assertIn('"-XUnboxedTuples"', block)
        self.assertIn('"-XUnliftedDatatypes"', block)
        self.assertIn('"-XCApiFFI"', block)
        # Pinned flag tokens (bkp46 -O, T20396 dump header) join the
        # concrete door only, each as one exact token: bare -O is
        # pinned opt level 1, the dump tokens set pinned dump /
        # suppress flags. No -O<n> or other -d* spelling is admitted.
        for tok in ('"-O"', '"-ddump-simpl"', '"-dsuppress-all"',
                    '"-dsuppress-uniques"'):
            with self.subTest(token=tok):
                self.assertEqual(block.count(tok), 1, tok)
        ext = src.split("backpackConcreteAllowedExtensions =", 1)[1].split("]", 1)[0]
        self.assertIn("LangExt.MagicHash", ext)
        self.assertIn("LangExt.UnboxedTuples", ext)
        self.assertIn("LangExt.UnliftedDatatypes", ext)
        self.assertIn("LangExt.CApiFFI", ext)
        # CApiFFI syntax is admitted only under the concrete door's
        # CApiFFI-gated refusing foreign hooks: any actual foreign
        # import/export in a CApiFFI-enabled Backpack unit aborts
        # typechecking before STG/Cmm/C-stub generation, so no
        # executable native call and no C header can be reached
        # (CTYPE on an ordinary datatype is inert there). The gate
        # reads the module's actual flags via pinned xoptM; every
        # non-CApiFFI case delegates to the pinned primed functions
        # unchanged, so previously admissible ccall programs (e.g.
        # via the Haskell2010 closure) stay admissible exactly.
        cap = backpack_capture_src()
        self.assertIn("tcForeignImportsHook = Just capiffiGatedForeignImports", cap)
        self.assertIn("tcForeignExportsHook = Just capiffiGatedForeignExports", cap)
        self.assertIn("xoptM LangExt.CApiFFI", cap)
        self.assertIn("tcForeignImports' decls", cap)
        self.assertIn("tcForeignExports' decls", cap)
        self.assertIn("refuses foreign imports in CApiFFI-enabled", cap)
        self.assertIn("refuses foreign exports in CApiFFI-enabled", cap)
        # UnboxedSums is only the pinned impliedXFlags consequence of
        # UnboxedTuples (effective-only), never a user token.
        self.assertIn("LangExt.UnboxedSums", ext)
        # UnliftedDatatypes' pinned impliedXFlags consequences
        # (DataKinds, StandaloneKindSignatures) are already in the
        # shared effective list, so no extra implied entry is added.
        shared_ext = src.split("backpackAllowedExtensions =\n", 1)[1].split("]", 1)[0]
        self.assertIn("LangExt.DataKinds", shared_ext)
        self.assertIn("LangExt.StandaloneKindSignatures", shared_ext)
    def test_negative_foreign_hook_refusal_is_capiffi_gated_not_unconditional(self):
        # Failing-first shape: the unconditional hooks refused every
        # non-empty foreign list, including previously admissible
        # non-CApiFFI ccall. Both hooks must now branch on the
        # actual CApiFFI flag and delegate otherwise; the refusal
        # throw may appear only under that branch.
        cap = backpack_capture_src()
        for fn, primed in (("capiffiGatedForeignImports", "tcForeignImports' decls"),
                           ("capiffiGatedForeignExports", "tcForeignExports' decls")):
            with self.subTest(fn=fn):
                body = cap.split(fn + " decls = do", 1)[1].split("\n\n", 1)[0]
                self.assertIn("xoptM LangExt.CApiFFI", body)
                self.assertIn("if capi && not (null decls)", body)
                self.assertLess(body.index("throwIO"), body.index(primed))
                self.assertLess(body.index("xoptM LangExt.CApiFFI"),
                                body.index("throwIO"))
    def test_negative_typecheck_and_concrete_exclusions_unchanged(self):
        src = native_session_src()
        tc_block = src.split("backpackAllowedPragmaOptions =\n", 1)[1].split("]", 1)[0]
        for bad in ('"-XMagicHash"', '"-XUnboxedTuples"', '"-XUnboxedSums"',
                    '"-XUnliftedDatatypes"', '"-XCApiFFI"'):
            with self.subTest(door="typecheck", bad=bad):
                self.assertNotIn(bad, tc_block)
        tc_ext = src.split("backpackAllowedExtensions =", 1)[1].split("]", 1)[0]
        for bad in ("LangExt.MagicHash", "LangExt.UnboxedTuples", "LangExt.UnboxedSums",
                    "LangExt.UnliftedDatatypes", "LangExt.CApiFFI"):
            with self.subTest(door="typecheck-ext", bad=bad):
                self.assertNotIn(bad, tc_ext)
        conc_block = src.split("backpackConcreteAllowedPragmaOptions =", 1)[1].split("]", 1)[0]
        # bkp46 -O / T20396 dump tokens are concrete-door only (the
        # typecheck door admits none of them); near-miss spellings and
        # unsafe flags stay refused on both doors. No broad pragma
        # gate is opened. CApiFFI is concrete-only syntax (above);
        # CLI -XCApiFFI stays denied.
        self.assertIn('"CApiFFI"', src.split("backpackDeniedExtensionNames =\n", 1)[1].split("]", 1)[0])
        for bad in ('"-O"', '"-ddump-simpl"', '"-dsuppress-all"', '"-dsuppress-uniques"'):
            with self.subTest(door="typecheck-flag", bad=bad):
                self.assertNotIn(bad, tc_block)
        for bad in ('"-XUnboxedSums"', '"-XTemplateHaskell"', '"-XQuasiQuotes"',
                    '"-XCPP"', '"-fobject-code"', '"-fplugin"',
                    '"-O0"', '"-O1"', '"-O2"', '"-ddump-simpl-iterations"',
                    '"-ddump-simpl-stats"', '"-ddump-stg"', '"-dsuppress-ticks"'):
            with self.subTest(door="concrete", bad=bad):
                self.assertNotIn(bad, conc_block)
        # The admitted flag tokens enable no extension: the concrete
        # effective-extension list is unchanged, and the concrete
        # session still runs the effective-defects gate on the
        # header-applied flags before plugins / doBackpack (asserted
        # in test_regression_concrete_session_uses_concrete_gates...).
        self.assertNotIn("LangExt.Optimize", src)
        # Typecheck session keeps the shared (narrower) gates.
        seg = src.split("backpackSession ::", 1)[1]
        self.assertNotIn("backpackConcrete", seg)
        self.assertIn("backpackPragmaOptionsAllowed (map unLoc srcOpts)", seg)
        self.assertIn("backpackEffectiveDefects df0 df3", seg)
    def test_negative_compile_mode_shape_still_refused(self):
        compile_shape = ["--backpack", "bkpreex10.bkp", "-O0"] + ALWAYS + ["-outputdir", "bkpreex10.out"]
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(compile_shape, backpack_typecheck_lane=True)
@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file()
                     and Path(live_paths()[2], "bkpreex10.bkp").is_file(),
                     "requires installed ghc, its boot archive and the upstream Backpack fixture")
class Bkp212LiveTest(unittest.TestCase):
    def run_live(self, recipe_text):
        with tempfile.TemporaryDirectory(prefix="bkp212-live-") as td:
            Path(td, "bkpreex10.bkp").write_text(recipe_text)
            cmd = [live_paths()[0], *self.production()]
            if sys.platform == "darwin":
                policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                          f'(allow file-write* (subpath "{Path(td).resolve()}") (literal "/dev/null"))')
                cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
            r = subprocess.run(cmd, cwd=td, env=dict(os.environ, TMPDIR=td),
                               capture_output=True, text=True, timeout=300)
            return r, [str(p) for p in Path(td).rglob("*.o")]
    def production(self):
        return argv_mod.production_argv(
            adapter.compile_arguments(tc_shape("bkpreex10"), backpack_typecheck_lane=True),
            Path(live_paths()[1]))
    def pristine(self):
        return Path(live_paths()[2], "bkpreex10.bkp").read_text()
    def golden(self):
        return Path(live_paths()[2], "bkpreex10.stderr").read_text()
    def test_live_regression_bkpreex10_exact_upstream(self):
        # Exact upstream .bkp (LANGUAGE ConstraintKinds) must typecheck
        # with full progress and no objects; previously refused by the
        # blanket non-empty-pragma gate.
        r, objects = self.run_live(self.pristine())
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, self.golden()); self.assertEqual(r.stderr, "")
        self.assertEqual(objects, [])
    def test_live_positive_more_allowlisted_extensions(self):
        text = self.pristine().replace("LANGUAGE ConstraintKinds",
                                       "LANGUAGE ConstraintKinds, TypeFamilies")
        r, objects = self.run_live(text)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, self.golden()); self.assertEqual(objects, [])
    def test_live_negative_unsafe_pragmas_deny_entire_list(self):
        base = self.pristine()
        cases = {
            "template_haskell": base.replace("ConstraintKinds", "TemplateHaskell"),
            "quasi_quotes": base.replace("ConstraintKinds", "QuasiQuotes"),
            "mixed_language_and_backend": "{-# OPTIONS_GHC -fobject-code #-}\n" + base,
            "options_magic_hash": "{-# OPTIONS_GHC -XMagicHash #-}\n" + base,
            "language_magic_hash_typecheck_only": base.replace(
                "ConstraintKinds", "MagicHash"),
            "language_unboxed_tuples_typecheck_only": base.replace(
                "ConstraintKinds", "UnboxedTuples"),
            "language_unlifted_datatypes_typecheck_only": base.replace(
                "ConstraintKinds", "UnliftedDatatypes"),
            "language_capiffi_typecheck_only": base.replace(
                "ConstraintKinds", "CApiFFI"),
            "options_preprocessor": "{-# OPTIONS_GHC -Fevil #-}\n" + base,
            "options_plugin": "{-# OPTIONS_GHC -fplugin=Foo #-}\n" + base,
            "options_codegen": "{-# OPTIONS_GHC -fobject-code #-}\n" + base.replace(
                "{-# LANGUAGE ConstraintKinds #-}\n", ""),
            # Typecheck door keeps its narrower policy: the concrete
            # door's pinned flag tokens refuse here, alone or mixed.
            "options_o_typecheck_only": "{-# OPTIONS_GHC -O #-}\n" + base,
            "options_dump_typecheck_only": (
                "{-# OPTIONS_GHC -ddump-simpl -dsuppress-all"
                " -dsuppress-uniques #-}\n" + base),
        }
        for name, text in cases.items():
            with self.subTest(name=name):
                r, objects = self.run_live(text)
                self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
                self.assertIn("flag-bearing pragmas", r.stderr + r.stdout)
                self.assertEqual(objects, [])
@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file()
                     and Path(live_paths()[2], "bkpreex10.bkp").is_file()
                     and Path(rep_poly_root(), "RepPolyBackpack2.bkp").is_file()
                     and Path(rep_poly_root(), "RepPolyBackpack5.bkp").is_file()
                     and Path(should_compile_root(), "bkp09.bkp").is_file()
                     and Path(should_compile_root(), "bkp15.bkp").is_file()
                     and Path(should_compile_root(), "bkp46.bkp").is_file()
                     and Path(should_compile_root(), "T20396.bkp").is_file(),
                     "requires installed ghc, its boot archive and upstream Backpack fixtures")
class Bkp212ConcreteLiveTest(unittest.TestCase):
    def run_concrete(self, stem, recipe_text):
        with tempfile.TemporaryDirectory(prefix="bkp212-concrete-") as td:
            Path(td, stem + ".bkp").write_text(recipe_text)
            argv = argv_mod.production_argv(concrete_shape(stem), Path(live_paths()[1]))
            cmd = [live_paths()[0], *argv]
            if sys.platform == "darwin":
                policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                          f'(allow file-write* (subpath "{Path(td).resolve()}") (literal "/dev/null"))')
                cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
            r = subprocess.run(cmd, cwd=td, env=dict(os.environ, TMPDIR=td),
                               capture_output=True, text=True, timeout=300)
            jars = sorted(p.name for p in Path(td, stem + ".out").rglob("*.jar")) \
                if Path(td, stem + ".out").exists() else []
            return r, jars
    def test_live_concrete_regression_reppolybackpack2_exact_upstream(self):
        # Exact upstream rep-poly recipe (LANGUAGE MagicHash,
        # UnboxedTuples): previously refused "flag-bearing pragmas".
        text = Path(rep_poly_root(), "RepPolyBackpack2.bkp").read_text()
        r, jars = self.run_concrete("RepPolyBackpack2", text)
        out = r.stderr + r.stdout
        self.assertEqual(r.returncode, 0, out)
        self.assertNotIn("flag-bearing pragmas", out)
        self.assertNotIn("refuses", out.lower())
        self.assertTrue(jars, out)
    def test_live_concrete_positive_minimal_magic_unboxed_recipe(self):
        base = Path(live_paths()[2], "bkpreex10.bkp").read_text()
        # Both upstream units still have a signature hole. They should
        # typecheck without code. Include a concrete unit that actually
        # uses both extensions to exercise the JAR assertion below.
        text = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\n" + base +
                "\nunit concrete where\n"
                "    module Pairs where\n"
                "        import GHC.Exts (Int#)\n"
                "        dup# :: Int# -> (# Int#, Int# #)\n"
                "        dup# x = (# x, x #)\n")
        r, jars = self.run_concrete("bkpreex10", text)
        out = r.stderr + r.stdout
        self.assertEqual(r.returncode, 0, out)
        self.assertNotIn("flag-bearing pragmas", out)
        self.assertTrue(jars, out)
    def test_live_concrete_regression_reppolybackpack5_exact_upstream(self):
        # Failing-first: RepPolyBackpack5 (LANGUAGE UnliftedDatatypes)
        # was refused "flag-bearing pragmas" on the concrete door.
        text = Path(rep_poly_root(), "RepPolyBackpack5.bkp").read_text()
        r, jars = self.run_concrete("RepPolyBackpack5", text)
        out = r.stderr + r.stdout
        self.assertEqual(r.returncode, 0, out)
        self.assertNotIn("flag-bearing pragmas", out)
        self.assertTrue(jars, out)
    def test_live_concrete_regression_bkp09_bkp15_exact_upstream(self):
        # Failing-first: exact upstream bkp09 (CApiFFI, no foreign decl)
        # and bkp15 (CApiFFI, CTYPE "Foo" on an ordinary datatype used
        # only as a Haskell constructor) were refused
        # "flag-bearing pragmas" on the concrete door.
        for stem in ("bkp09", "bkp15"):
            with self.subTest(stem=stem):
                text = Path(should_compile_root(), stem + ".bkp").read_text()
                r, jars = self.run_concrete(stem, text)
                out = r.stderr + r.stdout
                self.assertEqual(r.returncode, 0, out)
                self.assertNotIn("flag-bearing pragmas", out)
                self.assertTrue(jars, out)
    def test_live_concrete_regression_noncapiffi_ccall_delegates_and_publishes(self):
        # Failing-first: a non-CApiFFI recipe using ccall via the
        # Haskell2010 closure (ForeignFunctionInterface, no
        # CApiFFI) was refused "refuses foreign imports" by the
        # unconditional hooks, although it was admissible before
        # they existed. The hooks now gate on the actual CApiFFI
        # flag and delegate to pinned tcForeignImports' unchanged;
        # the existing explicitly supported direct ccall signature
        # (ccall unsafe "getMonotonicNSec" :: IO Word64, the
        # production foreign row) captures and publishes as before.
        recipe = (
            '{-# LANGUAGE Haskell2010, MagicHash, UnboxedTuples #-}\n'
            'unit a where\n'
            '    module M where\n'
            '        import GHC.Prim (State#, RealWorld, Word64#)\n'
            '        import GHC.Types (IO(..))\n'
            '        import GHC.Word (Word64(..))\n'
            '        foreign import ccall unsafe "getMonotonicNSec" cMono :: IO Word64\n'
            '        {-# NOINLINE mono #-}\n'
            '        mono :: State# RealWorld -> (# State# RealWorld, Word64# #)\n'
            '        mono s = case cMono of\n'
            '            IO f -> case f s of (# t, W64# x #) -> (# t, x #)\n')
        r, jars = self.run_concrete("bkpreex10", recipe)
        out = r.stderr + r.stdout
        self.assertEqual(r.returncode, 0, out)
        self.assertNotIn("refuses foreign", out)
        self.assertNotIn("flag-bearing pragmas", out)
        self.assertTrue(jars, out)
    def test_live_concrete_negative_capi_without_capiffi_extension_refuses_pinned(self):
        # Delegation is exact: capi syntax without the CApiFFI
        # extension is refused by pinned parsing/typechecking, not
        # by the Backpack hook (whose message must be absent), and
        # nothing publishes.
        recipe = (
            '{-# LANGUAGE Haskell2010 #-}\n'
            'unit a where\n'
            '    module M where\n'
            '        foreign import capi "foo.h bar" bar :: Int -> Int\n'
            '        x = bar\n')
        r, jars = self.run_concrete("bkpreex10", recipe)
        out = r.stderr + r.stdout
        self.assertNotEqual(r.returncode, 0, out)
        self.assertNotIn("refuses foreign", out)
        self.assertEqual(jars, [])
    def test_live_concrete_negative_foreign_decls_refuse_under_capiffi(self):
        # Admitted CApiFFI is syntax-only under the gated hooks:
        # an actual foreign import/export (capi or ccall) in a unit
        # body refuses at typechecking, before any C stub/header or
        # executable native call, with no jars published.
        cases = {
            "foreign_import_capi": (
                '{-# LANGUAGE CApiFFI #-}\nunit a where\n    module M where\n'
                '        foreign import capi "foo.h bar" bar :: Int -> Int\n'
                '        x = bar\n'),
            "foreign_export_capi": (
                '{-# LANGUAGE CApiFFI #-}\nunit a where\n    module M where\n'
                '        foreign export capi "bar" bar :: Int -> Int\n'
                '        bar x = x\n'),
            "foreign_import_ccall": (
                '{-# LANGUAGE CApiFFI #-}\nunit a where\n    module M where\n'
                '        foreign import ccall "bar" bar :: Int -> Int\n'
                '        x = bar\n'),
            "foreign_export_ccall": (
                '{-# LANGUAGE CApiFFI #-}\nunit a where\n    module M where\n'
                '        foreign export ccall "bar" bar :: Int -> Int\n'
                '        bar x = x\n'),
        }
        for name, recipe in cases.items():
            with self.subTest(name=name):
                r, jars = self.run_concrete("bkpreex10", recipe)
                out = r.stderr + r.stdout
                self.assertNotEqual(r.returncode, 0, out)
                self.assertIn("refuses foreign", out)
                self.assertEqual(jars, [])
    def test_live_concrete_regression_bkp46_t20396_exact_upstream(self):
        # Failing-first: exact upstream bkp46 (OPTIONS_GHC -O) and
        # T20396 (-ddump-simpl -dsuppress-all -dsuppress-uniques)
        # refused "flag-bearing pragmas" on the concrete door. The
        # pinned pipeline itself must emit T20396's Tidy Core dump;
        # nothing is synthesized here.
        for stem in ("bkp46", "T20396"):
            with self.subTest(stem=stem):
                text = Path(should_compile_root(), stem + ".bkp").read_text()
                r, jars = self.run_concrete(stem, text)
                out = r.stderr + r.stdout
                self.assertEqual(r.returncode, 0, out)
                self.assertNotIn("flag-bearing pragmas", out)
                self.assertTrue(jars, out)
                if stem == "T20396":
                    self.assertIn("Tidy Core", out)
                    self.assertIn("Result size of Tidy Core", out)
                    self.assertIn("$trModule", out)
                else:
                    self.assertNotIn("Tidy Core", out)
    def test_live_concrete_positive_each_flag_token_alone(self):
        text = Path(rep_poly_root(), "RepPolyBackpack2.bkp").read_text()
        for tok in ("-O", "-ddump-simpl", "-dsuppress-all", "-dsuppress-uniques"):
            with self.subTest(token=tok):
                r, jars = self.run_concrete(
                    "RepPolyBackpack2", "{-# OPTIONS_GHC " + tok + " #-}\n" + text)
                out = r.stderr + r.stdout
                self.assertEqual(r.returncode, 0, out)
                self.assertNotIn("flag-bearing pragmas", out)
                self.assertTrue(jars, out)
                if tok == "-ddump-simpl":
                    self.assertIn("Tidy Core", out)
    def test_live_concrete_negative_near_miss_and_mixed_headers_refuse(self):
        # No broad pragma gate: near-miss spellings and any unsafe
        # token mixed into an admitted one deny the entire list
        # with no jars.
        text = Path(rep_poly_root(), "RepPolyBackpack2.bkp").read_text()
        cases = {
            "options_o2": "{-# OPTIONS_GHC -O2 #-}\n" + text,
            "options_o0": "{-# OPTIONS_GHC -O0 #-}\n" + text,
            "dump_iterations": "{-# OPTIONS_GHC -ddump-simpl-iterations #-}\n" + text,
            "mixed_o_plugin": "{-# OPTIONS_GHC -O -fplugin=Foo #-}\n" + text,
            "mixed_dump_codegen": (
                "{-# OPTIONS_GHC -ddump-simpl -fobject-code #-}\n" + text),
        }
        for name, recipe in cases.items():
            with self.subTest(name=name):
                r, jars = self.run_concrete("RepPolyBackpack2", recipe)
                out = r.stderr + r.stdout
                self.assertNotEqual(r.returncode, 0, out)
                self.assertIn("flag-bearing pragmas", out)
                self.assertEqual(jars, [])
    def test_live_concrete_negative_other_extensions_still_refuse(self):
        text = Path(rep_poly_root(), "RepPolyBackpack2.bkp").read_text()
        cases = {
            "template_haskell": text.replace("MagicHash", "TemplateHaskell"),
            "unboxed_sums_not_user_grantable": text.replace("UnboxedTuples", "UnboxedSums"),
        }
        for name, recipe in cases.items():
            with self.subTest(name=name):
                r, jars = self.run_concrete("RepPolyBackpack2", recipe)
                out = r.stderr + r.stdout
                self.assertNotEqual(r.returncode, 0, out)
                self.assertEqual(jars, [])
if __name__ == "__main__":
    unittest.main()
