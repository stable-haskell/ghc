#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 createcheck115 triad: static createAdjustor lowering.

Regression: ffi006 (``foreign import ccall "wrapper"``) refused at
compile time with ``unsupported foreign call or signature
("ccall","unsafe","createAdjustor",[addr])`` because production
lowering had no family for the pinned ``dsCFExportDynamic``
expansion ``ccall unsafe createAdjustor(sp#, f_helper, <type
string>, s1#) -> [addr]``.  Positive (+): a wrapper-only program
(pure and IO flavours, no ``<dynamic>``) compiles with the
installed compiler to a Loader-checked jar exporting both
wrappers, and the dumped MSTG carries the exact ``LL`` type
descriptor (``4c4c``) for both.  Negative (-): the same dumped
MSTG with safety flipped to ``safe``, the static flag dropped,
the wrapper label flipped to ``data``, or its helper name emptied
refuses fail-closed naming createAdjustor, writing no jar.
"""
from __future__ import annotations
import json, re, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

HS = """{-# LANGUAGE ForeignFunctionInterface #-}
module WrapMod where
import Foreign
type F = Int -> Int
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrapP :: F -> IO (FunPtr F)
foreign import ccall "wrapper" wrapIO :: IOF -> IO (FunPtr IOF)
"""
PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""
STATIC = '(foreign-static "ccall" "unsafe" "createAdjustor" t)'
LABEL = re.compile(r'\(label "([^"]+)" "function"\)')

class CreateCheck115(InstalledCompilerFixture):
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
    def loader_ok(self, land, jar):
        rts = self.libexec / "rts-classes"
        (land / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        javac = subprocess.run([str(self.jdk / "javac"), "-cp", str(rts), "LoaderProbe.java"],
                               cwd=land, timeout=120, capture_output=True)
        self.assertEqual(javac.returncode, 0, javac.stderr[-2000:])
        cmd = [str(self.jdk / "java"), "-Xmx256m", "-XX:-UsePerfData",
               "-cp", f"{rts}:{land}:{jar}", "LoaderProbe", str(jar), "hs/main/WrapMod"]
        res = self.run_program(cmd)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[-2000:])
        self.assertIn(b"LOADER-OK hs/main/WrapMod", res.stdout)
    def test_regression_wrapper_only_program_compiles_and_loads(self):
        land = self.land("regression")
        self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                "WrapMod.hs", "-o", "wrap.jar"], "wrap.jar", land)
        jar = land / "wrap.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertEqual(sorted(n for n in z.namelist() if n.endswith(".class")),
                             ["hs/main/WrapMod.class"])
            code = z.read("hs/main/WrapMod.class")
        self.assertIn(b"createAdjustor", code, "no MallocOps.createAdjustor call in class")
        self.loader_ok(land, jar)
    def test_positive_both_flavours_and_exact_descriptor(self):
        land = self.land("positive")
        self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                "WrapMod.hs", "-o", "wrap.jar"], "wrap.jar", land)
        with zipfile.ZipFile(land / "wrap.jar") as z:
            rows = json.loads(z.read("hs/main/WrapMod.link.json"))["bindings"]
        names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
        self.assertTrue({"wrapP", "wrapIO"} <= names, f"missing wrappers: {sorted(names)}")
        text = self.dump(land)
        self.assertEqual(text.count('(string "4c4c")'), 2, "exact LL descriptor per wrapper")
        self.assertEqual(len(LABEL.findall(text)), 2, "one function label per wrapper")
    def test_negative_malformed_createAdjustor_refused(self):
        text = self.dump(self.land("negsrc"))
        cases = {
            "safe": text.replace(STATIC, STATIC.replace('"unsafe"', '"safe"')),
            "nonstatic": text.replace(STATIC, STATIC.replace(" t)", " f)")),
            "datalabel": LABEL.sub(r'(label "\1" "data")', text),
            "emptylabel": LABEL.sub('(label "" "function")', text),
        }
        for tag, mutated in cases.items():
            with self.subTest(tag=tag):
                self.assertNotEqual(mutated, text)
                land = self.cwd / f"neg-{tag}"; land.mkdir(parents=True, exist_ok=True)
                (land / f"Mut{tag}.mstg").write_text(mutated, encoding="utf-8")
                res = self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                              f"Mut{tag}.mstg", "-o", "bad.jar"],
                                   "bad.jar", land, ok=False)
                self.assertIn(b"createAdjustor", res.stderr)

if __name__ == "__main__":
    unittest.main()
