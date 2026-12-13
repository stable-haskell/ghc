#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Keep fresh ordinals unique across non-recursive let scopes.

Regression: upstream tcrun041.hs through --emit-mstg --entry main
reported shadowing and representation drift for v:main_sat:22. The
non-recursive RHS must share the supply but not see the binder.
Positive (+): many binds whose case scrutinees are themselves
nested unboxed-tuple cases, plus same-named nested case/let temps,
emit clean MSTG (no shadow/drift refusal, non-empty stdout).
Negative (-): unbound, ill-typed and truncated variants of the
regression source are refused fail-closed with empty stdout.
Installed fixture via env (GHC_JVM_EXE_GHC / BOOT_ARCHIVE_JAR or
GHC_JVM_PRODUCTION_BOOT_JAR / GHC_JVM_GHC_LIBDIR); missing artifacts
skip, never fake a pass. No source-text assertions: only exit
status and emitted/refused output behavior.
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR")
            or os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
# Verbatim upstream testsuite tcrun041.hs (pinned GHC 9.14.1).
TCRUN041 = """{-# LANGUAGE TupleSections, UnboxedTuples #-}
module Main where

a :: Int -> (Int, Bool)
a = ( , True)

b :: Bool -> (Int, Bool)
b = (1, )

c :: a -> (a, Bool)
c = (, True || False)

d = (,1,)


e = (# , True #)

f = (# 1, #)

g = (# , True || False #)

h = (# ,1, #)


unchanged :: a -> (# Int #)
unchanged _binding = (# 1 #)

main = do
    print (a 1, b False, c "Hello", c 1337, d "Yeah" "Baby")
    case e 1 of { (# x1, x2 #) ->
    case f False of { (# x3, x4 #) ->
    case g "Hello" of { (# x5, x6 #) ->
    case g 1337 of { (# x7, x8 #) ->
    case h "Yeah" "Baby" of { (# x9, x10, x11 #) ->
    print (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11) }}}}}

"""
def many_binds(n=18):
    fns = "".join(
        f"s{i} :: Int -> Int\n"
        f"s{i} x = case (case (# x, x + {i} #) of {{ (# p, q #) -> (# p, q #) }}) of "
        f"{{ (# y, w #) -> case (# w, y #) of {{ (# y, z #) -> y - z + {i} }} }}\n"
        for i in range(n))
    return ("{-# LANGUAGE UnboxedTuples #-}\nmodule Pos where\n"
            "import Prelude\n" + fns +
            "entry :: Int -> Int\nentry x = " + " + ".join(f"s{i} x" for i in range(n)) + "\n")
BAD_UNKNOWN = TCRUN041.replace("case e 1 of", "case missing_fn 1 of", 1)
BAD_TYPE = TCRUN041.replace('print (a 1, b False, c "Hello", c 1337, d "Yeah" "Baby")',
                            'print (a "x", b False, c "Hello", c 1337, d "Yeah" "Baby")', 1)
BAD_TRUNC = TCRUN041[:len(TCRUN041) // 2]
class CaseScope109TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        tmp = tempfile.TemporaryDirectory(prefix="casescope109-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        cls.env = {k: os.environ[k] for k in ("HOME", "PATH", "TMPDIR", "LANG") if k in os.environ}
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    def emit_mstg(self, name, text, entry="main", ok=True):
        src = self.cwd / f"{name}.hs"; src.write_text(text, encoding="utf-8")
        res = subprocess.run([str(EXE), "--emit-mstg", "--entry", entry, src.name],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        err = (res.stdout + res.stderr).decode("utf-8", "replace")
        self.assertEqual(res.returncode == 0, ok, err[:2000])
        if ok:
            self.assertGreater(len(res.stdout), 0, "accepted compile emitted no MSTG")
            self.assertNotIn("shadows enclosing binder", err)
            self.assertNotIn("binder rep drift", err)
        else:
            self.assertEqual(res.stdout, b"", "refused compile emitted MSTG")
        return res
    def test_regression_tcrun041_emit_mstg_entry_main(self):
        self.assertNotEqual(BAD_UNKNOWN, TCRUN041); self.assertNotEqual(BAD_TYPE, TCRUN041)
        self.emit_mstg("Main", TCRUN041, entry="main")
    def test_positive_nested_scrutinee_cases_and_shadowed_temps(self):
        self.emit_mstg("Pos", many_binds(), entry="entry")
        self.emit_mstg("Main", TCRUN041, entry="main")
    def test_positive_nonrecursive_let_case_scopes(self):
        self.emit_mstg("Main", """module Main where
f :: Maybe Int -> Int -> Int
f v x = let y = case v of Just y -> y + x; Nothing -> x
        in case v of Just x -> y * x; Nothing -> y
main = print (f (Just 3) 4, f Nothing 5)
""")
    def test_negative_unbound_illtyped_truncated_refused_empty(self):
        self.emit_mstg("Main", BAD_UNKNOWN, ok=False)
        self.emit_mstg("Main", BAD_TYPE, ok=False)
        self.emit_mstg("Main", BAD_TRUNC, ok=False)
        self.emit_mstg("Main", TCRUN041, entry="main")
if __name__ == "__main__":
    unittest.main()
