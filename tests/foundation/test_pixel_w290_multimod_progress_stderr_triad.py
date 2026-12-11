#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w290-p03): multi-module progress stderr parity.

Regression (T23829_tardy pixel stderr diff): a ``--make`` multi-module
link build prints ``[i of n] Compiling ...`` from the frontend but no
``[n of n] Linking ...`` line, since the frontend runs ``-no-link`` and
the driver's own link stage stayed silent. Stock GHC 9.14 renders
``[1 of 3] Compiling Aux ...``, ``[2 of 3] Compiling Main ...``,
``[3 of 3] Linking prog`` (linking is the final counted step).
Positive (+): ``Main.linkingProgressLine`` renders that final step,
the SourceDriver local-import closure counts transitive modules, and
the emission gate fires only for published link-lane verbose builds
with >= 2 local modules. Negative (-): the formatter fails closed on
bad counts/spellings, the gate stays shut for ``-c``/``-v0``/unpublished
/single-module builds, and a failed ``Main`` compile emits no Linking.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "import java.nio.file.*;import java.util.*;"
         "public class Probe290{"
         "static String runMain(String[]a){var o=new ByteArrayOutputStream();"
         "var old=System.err;System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=Main.run(a);}finally{System.setErr(old);}"
         "return rc+\"|\"+o.toString(StandardCharsets.UTF_8).replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]x){String m=x[0];String[]a="
         "java.util.Arrays.copyOfRange(x,1,x.length);"
         "try{switch(m){"
         "case \"F\"->System.out.println(Main.linkingProgressLine("
         "Integer.parseInt(a[0]),a[1]));"
         "case \"C\"->{List<Path>r=new ArrayList<>();"
         "for(int i=1;i<a.length;i++)r.add(Path.of(a[i]));"
         "System.out.println(SourceDriver.localModuleClosureCount("
         "Path.of(a[0]),r,List.of(Path.of(a[0]))));}"
         "case \"G\"->System.out.println(SourceDriver.shouldEmitLinkingProgress("
         "Boolean.parseBoolean(a[0]),Boolean.parseBoolean(a[1]),"
         "Boolean.parseBoolean(a[2]),Integer.parseInt(a[3])));"
         "case \"M\"->System.out.println(runMain(a));"
         "default->System.out.println(\"bad-mode\");}}"
         "catch(IllegalArgumentException|NullPointerException e){"
         "System.out.println(\"REJ:\"+e.getClass().getSimpleName());}}}")
def _built() -> bool:
    return all((ROOT / ".build/jvm" / d / "ghcjvm").is_dir()
               for d in ("compiler", "rts", "validator"))
class W290Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-"))
        (cls.tmp / "Aux.hs").write_text("module Aux where\nx = 1\n", encoding="utf-8")
        (cls.tmp / "Deep.hs").write_text("module Deep where\nd = 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text(
            "module Main where\nimport Aux (x)\nimport qualified Deep\nmain = print x\n",
            encoding="utf-8")
        (cls.tmp / "Solo.hs").write_text("module Solo where\ns = 1\n", encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe290.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"],
                                   classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def probe(self, *args: str) -> str:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        proc = subprocess.run(["java", "-cp", self.cp, "Probe290", *args],
                              capture_output=True, text=True, timeout=180,
                              cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        return proc.stdout.strip()
    def test_regression_multimod_linking_line_and_closure(self) -> None:
        # Failing-first: before the fix no Linking step was rendered at
        # all (frontend is -no-link; the link stage was silent).
        self.assertEqual(self.probe("F", "2", "prog"), "[3 of 3] Linking prog")
        self.assertEqual(self.probe("F", "1", "Main"), "[2 of 2] Linking Main")
        self.assertEqual(self.probe("C", str(self.tmp), str(self.tmp / "Main.hs")), "3")
        self.assertEqual(self.probe("C", str(self.tmp), str(self.tmp / "Solo.hs")), "1")
    def test_positive_gate_and_main_formatter(self) -> None:
        self.assertEqual(self.probe("G", "true", "false", "true", "2"), "true")
        self.assertEqual(self.probe("G", "true", "false", "true", "5"), "true")
        self.assertEqual(self.probe("F", "4", "T23829_tardy"),
                         "[5 of 5] Linking T23829_tardy")
    def test_negative_bad_inputs_and_silent_lanes(self) -> None:
        self.assertEqual(self.probe("F", "0", "prog"), "REJ:IllegalArgumentException")
        self.assertEqual(self.probe("F", "-1", "prog"), "REJ:IllegalArgumentException")
        self.assertEqual(self.probe("F", "2", ""), "REJ:IllegalArgumentException")
        for args in (("false", "false", "true", "3"), ("true", "true", "true", "3"),
                     ("true", "false", "false", "3"), ("true", "false", "true", "1"),
                     ("true", "false", "true", "0")):
            with self.subTest(args=args):
                self.assertEqual(self.probe("G", *args), "false")
        rc, _, err = self.probe("M", "-v1", "--jar", "out.jar",
                                "missing000999.jstg.json").partition("|")
        self.assertNotEqual(rc.strip(), "0")
        self.assertNotIn("Linking", err)
if __name__ == "__main__":
    unittest.main()
