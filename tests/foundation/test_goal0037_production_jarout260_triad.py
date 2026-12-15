#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 jarout260 triad: graph-based implicit executable output.

Regression (Astra): ``Lib.hs`` declaring ``Lib`` plus ``App.hs``
declaring ``Main`` (imports ``Lib``) under ``-main-is Main.main``
with no ``-o`` used to synthesize ``-o Lib`` -- clobbering ``Lib``
and leaving a stale ``App``. The adapter now synthesizes no ``-o``
and parses no Haskell: on exactly the no-``-o`` link lane it emits
the private ``--testsuite-implicit-output`` trigger, and GhcdMain
names the output ``dropExtension`` of the pinned graph's actual
main source (upstream ``guessOutputFile``), guarded fail-closed
(cwd containment, symlink/hardlink/source protection) pre-write.
Positive (+): ``T13727g`` (``src-exe/AltMain.hs``, ``-main-is AltMain.alt_main``),
transitive main, bare/module-only ``-main-is`` and bare ``--entry``
shapes all carry the trigger once and no guessed ``-o``; explicit
``-o`` and ``-odir``/``--out-dir`` lanes ride verbatim with no
trigger; compile-only lanes invent neither.
Negative (-): a trigger in forwarded argv (any lane/spelling)
refuses, explicit ``-o -`` keeps refusing, and bad lanes still fail
closed; escape/symlink refusal moved to the driver guard below.
Pure ``production_argv`` plus GhcdMain source invariants.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
TRIGGER = "--testsuite-implicit-output"


class Jarout260Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-jarout260-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        files = (("src-exe/AltMain.hs", "AltMain"), ("src-exe/Main.hs", "Main"), ("src-lib/M1.hs", "M1"),
                 ("Main.hs", "Main"), ("Lib.hs", "Lib"), ("App.hs", "Main"), ("T13704b1.hs", "T13704b1"), ("T13704b2.hs", "T13704b2"))
        for rel, mod in files:
            p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_text(f"module {mod} where\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def outputs(self, out):
        got = []
        for i, t in enumerate(out):
            if t == "-o":
                got.append(out[i + 1])
            elif t.startswith("-o") and len(t) > 2 and not t.startswith(("-odir", "-opt")):
                got.append(t[2:])
        return got
    def implicit_link(self, args):
        out = self.translate(args)
        self.assertEqual(out[5:7], ["--entry", "main"])
        self.assertNotIn("-c", out)
        self.assertEqual(out.count(TRIGGER), 1)
        self.assertEqual(self.outputs(out), [])
        return out
    def test_regression_astra_lib_app_no_guessed_output(self):
        out = self.implicit_link(["Lib.hs", "App.hs", "-main-is", "Main.main"])
        self.assertIn("Lib.hs", out); self.assertIn("App.hs", out)
        self.assertNotIn("Lib", self.outputs(out))
    def test_regression_t13727g_trigger_not_stdout(self):
        out = self.implicit_link(["src-exe/AltMain.hs", "-main-is", "AltMain.alt_main", "-isrc-exe", "-isrc-lib", "-Wmissing-home-modules"])
        self.assertIn("src-exe/AltMain.hs", out)
    def test_positive_main_is_and_entry_shapes_carry_trigger(self):
        cases = [["AltMain", "-main-is", "AltMain.alt_main", "-isrc-exe"],
                 ["src-exe/AltMain.hs", "src-exe/Main.hs", "-main-is=AltMain.alt_main"],
                 ["T13704b1.hs", "T13704b2.hs", "-main-is", "T13704b2.program"],
                 ["Main.hs", "-main-is", "foo"], ["Main.hs", "-main-is", "Main"],
                 ["Main.hs", "-main-is", "Main.main"], ["Lib.hs", "Main.hs", "--entry", "main"],
                 ["Main", "-isrc-exe", "--entry", "main"],
                 # Transitive main: never a root, so no first-root guess.
                 ["Main.hs", "-main-is", "AltMain.alt_main", "-isrc-exe"]]
        for args in cases:
            with self.subTest(args=args):
                self.implicit_link(args)
    def test_positive_explicit_o_and_odir_unchanged_no_trigger(self):
        out = self.translate(["Main.hs", "-main-is", "foo", "-o", "app.jar"])
        self.assertEqual(self.outputs(out), ["app.jar"]); self.assertNotIn(TRIGGER, out)
        for flag in ("-odir", "--out-dir"):
            with self.subTest(flag=flag):
                out = self.translate(["Main.hs", "-main-is", "foo", flag, "obj"])
                self.assertEqual(self.outputs(out), []); self.assertNotIn(TRIGGER, out); self.assertIn(flag, out)
    def test_positive_compile_only_invents_nothing(self):
        for args in (["-c", "Main.hs"], ["Main.hs"], ["-fno-code", "Main.hs"], ["-c", "Lib.hs", "-o", "L.o"]):
            with self.subTest(args=args):
                out = self.translate(args)
                self.assertNotIn("--entry", out); self.assertNotIn(TRIGGER, out)
                if "-o" not in args:
                    self.assertEqual(self.outputs(out), [])
    def test_driver_graph_contract_in_ghcdmain_source(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        adapter = (ROOT / "scripts/unified_testsuite_argv.py").read_text(encoding="utf-8")
        for needle in ("ExecutableWithGraph cb", "captureSourcesWithGraph",
                       "resolveTestsuiteImplicitOutput", "dropExtension mainSrc",
                       "newIORef", "writeIORef graphRef", "getSymbolicLinkStatus",
                       "fileID", "escapes the working directory", TRIGGER,
                       "ccTestsuiteImplicitOutput cfg && not bootAppMode"):
            self.assertIn(needle, ghcd)
        self.assertNotIn("_implicit_exe_output", adapter)
        self.assertNotIn("ordered_roots[0]", adapter)
    def test_negative_user_supplied_trigger_refuses(self):
        for args in (["Main.hs", "-main-is", "Main.main", TRIGGER], [TRIGGER, "Main.hs", "-main-is", "Main.main"],
                     ["Main.hs", "-main-is", "Main.main", TRIGGER + "=x"], ["-c", "Main.hs", TRIGGER],
                     ["Main.hs", "-o", "a.jar", TRIGGER]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_explicit_stdout_o_refuses(self):
        for args in (["Main.hs", "-o", "-"], ["Main.hs", "-o-"],
                     ["Main.hs", "-o", "-x"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_bad_lanes_refuse(self):
        for args in (["Main.hs", "-main-is", "foo", "-bogus-flag"], ["-c", "Main.hs", "-main-is", "Main.main"],
                     ["Main.hs", "-main-is", "foo", "-o", "a.jar", "-o", "b.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_positive_escape_and_symlink_shapes_defer_to_driver_guard(self):
        # Adapter guesses nothing; GhcdMain's guards refuse pre-write.
        (self.dir / "Main").symlink_to(self.dir / "Lib.hs")
        self.implicit_link(["Main.hs", "-main-is", "Main.main"])
        work = self.dir / "work"; work.mkdir(); os.chdir(work); self.implicit_link(["../Main.hs", "-main-is", "Main.main"])
        os.chdir(self.dir)
    def test_driver_canonical_duplicate_identity(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        for needle in ("Note [Duplicate module source identity]",
                       "canonExisting <- canonPath (modPath existing)",
                       "canonExisting == canonP",
                       "are different source files claiming module"):
            self.assertIn(needle, ghcd)
        self.assertNotIn("modPath existing /= p", ghcd)
    def test_driver_genuine_link_progress_contract(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        for needle in ("captureSourcesWithGraph cliCaptureAbort captureGraph captureCfg implicitRoots",
                       "dedupCanonicalRoots hsInputs", "publishedGraph <- readIORef graphRef",
                       "Just (_, _, _, announce) -> announce"):
            self.assertIn(needle, ghcd)
        self.assertNotIn("captureGraph captureCfg (map modPath topo)", ghcd)
        for needle in ("Note [Implicit-output link progress in capture]", "snd idx + 1",
                       "messager session (total, total)", "LinkNode deps (homeUnitId_ active)"):
            self.assertIn(needle, capture)


if __name__ == "__main__":
    unittest.main()
