#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 care122 triad: malformed createAdjustor lanes fail closed.

Regression: a re-entered .mstg whose createAdjustor carrier (the
enabled makeStablePtr# StablePtr# on the addr lane) is a variable
with no recorded addr formal rep and no planned SlotAddr static
was accepted via ``Nothing -> pure ()``, emitting a load lowerRArg
could not prove reference-lane safe -- unverifiable bytecode
(VerifyError at class load) instead of a compile-time refusal.
Positive (+): the real pinned wrapper shape (pure and IO
flavours, addr formal carrier + descriptor case binder, the
exact ``4c4c`` type string) compiles to a Loader-checked jar.
Negative (-): the same dumped MSTG with the carrier or the
type-string variable swapped for the unrecorded top-level
``target`` ident refuses fail-closed naming the lane, no jar.
"""
from __future__ import annotations
import re, subprocess, unittest, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HS = """{-# LANGUAGE ForeignFunctionInterface #-}
module WrapMod where
import Foreign
type F = Int -> Int
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrapP :: F -> IO (FunPtr F)
foreign import ccall "wrapper" wrapIO :: IOF -> IO (FunPtr IOF)
target :: Int -> Int
target x = x + 1
useT :: IO (FunPtr F)
useT = wrapP target
"""
STATIC = '(foreign-static "ccall" "unsafe" "createAdjustor" t)'
VAR = re.compile(r'\(var (\(ident [^()]*?\))\)')
TARGET = re.compile(r'\(ident [^()]*?"target"[^()]*?\)')

class Care122(InstalledCompilerFixture):
    def land(self, name):
        d = self.cwd / name; d.mkdir(parents=True, exist_ok=True)
        (d / "WrapMod.hs").write_text(HS, encoding="utf-8")
        return d
    def dump(self, land):
        res = subprocess.run([str(self.ghc), "--dump-mstg", "-", "--rts-abi=production",
                              "--boot-jar", self.libexec / "boot.jar", "--entry", "main", "WrapMod.hs"],
                             cwd=land, timeout=300, capture_output=True, env=self.child)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        text = res.stdout.decode()
        self.assertIn(STATIC, text)
        return text
    def swap_var(self, text, which):
        """Replace the carrier (0) or type-string (1) var ident in the
        first createAdjustor args with the unrecorded top-level
        ``target`` ident (no addr formal rep, no SlotAddr static)."""
        tgt = TARGET.search(text)
        self.assertIsNotNone(tgt, "target ident not in dump")
        idx = text.index(STATIC)
        seg = text[idx:idx + 3000]
        vars_ = list(VAR.finditer(seg))
        self.assertGreaterEqual(len(vars_), 2, "createAdjustor var args not found")
        m = vars_[which]
        a, b = idx + m.start(1), idx + m.end(1)
        return text[:a] + tgt.group(0) + text[b:]
    def compile_mstg(self, tag, mutated):
        land = self.cwd / f"mut-{tag}"; land.mkdir(parents=True, exist_ok=True)
        (land / f"Mut{tag}.mstg").write_text(mutated, encoding="utf-8")
        res = self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                      "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                      f"Mut{tag}.mstg", "-o", "bad.jar"],
                           "bad.jar", land, ok=False)
        self.assertFalse((land / "bad.jar").exists(), "refusal must write no jar")
        return res
    def loader_ok(self, land, jar):
        rts = self.libexec / "rts-classes"
        (land / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        javac = subprocess.run([str(self.jdk / "javac"), "-cp", str(rts), "LoaderProbe.java"],
                               cwd=land, timeout=120, capture_output=True)
        self.assertEqual(javac.returncode, 0, javac.stderr[-2000:])
        res = self.run_program([str(self.jdk / "java"), "-Xmx256m", "-XX:-UsePerfData",
                                "-cp", f"{rts}:{land}:{jar}", "LoaderProbe", str(jar), "hs/main/WrapMod"])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[-2000:])
        self.assertIn(b"LOADER-OK hs/main/WrapMod", res.stdout)
    def build(self, land):
        self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                "WrapMod.hs", "-o", "wrap.jar"], "wrap.jar", land)
        return land / "wrap.jar"
    def test_regression_unrecorded_carrier_refused(self):
        text = self.dump(self.land("regsrc"))
        res = self.compile_mstg("carrier", self.swap_var(text, 0))
        self.assertIn(b"createAdjustor carrier", res.stderr)
        self.assertIn(b"no addr formal rep", res.stderr)
    def test_positive_real_wrapper_shape_loads(self):
        land = self.land("positive")
        jar = self.build(land)
        with zipfile.ZipFile(jar) as z:
            self.assertIn(b"createAdjustor", z.read("hs/main/WrapMod.class"))
        self.assertEqual(self.dump(land).count('(string "4c4c")'), 2)
        self.loader_ok(land, jar)
    def test_negative_unrecorded_typestring_refused(self):
        text = self.dump(self.land("negsrc"))
        res = self.compile_mstg("typestr", self.swap_var(text, 1))
        self.assertIn(b"createAdjustor type-string", res.stderr)
        self.assertIn(b"no addr formal rep", res.stderr)

if __name__ == "__main__":
    unittest.main()
