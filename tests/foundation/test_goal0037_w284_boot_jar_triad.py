#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""GOAL 0037 w284-s9a triad: JvmBootArchiveLower -> JvmEmitVerify ->
ExecutableJarAssembler emit verified executable JARs in-process
(deterministic ZIP order, zero Python/subprocess at compile time,
HotSpot -Xverify:all on the runnable output)."""
from __future__ import annotations

import subprocess, unittest, zipfile
from pathlib import Path

from _jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
SCRATCH = ROOT / ".build" / "w284s9a"
PINNED_GHC = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
DRIVER = r'''
module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import MstgAst
import JvmBootArchiveLower (compileBootArchiveToExecutableJar, compileBootArchiveToJar, bcsClasses)
import ExecutableJarAssembler (verifyStoredBridgeClasses)
import JarWriter (ZipEntryRaw (..), crc32)
kernelModule :: MstgModule
kernelModule = MstgModule "test" "KernelW284" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind entryBinder (MThunk kernelBody)]]
  where
    entryBinder = MstgBinder (MstgIdent (Just "test") (Just "KernelW284") "v" "main" Nothing Nothing) [MstgRep "int"] (Just True)
    kernelBody = MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "40"), MLitArg (NumberLit "int" "2")] [MstgRep "int"] Nothing
badBytes :: BS.ByteString
badBytes = BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 99, 0, 1]
main :: IO ()
main = getArgs >>= \args -> case args of
  ("good" : j1 : j2 : _) -> case compileBootArchiveToExecutableJar [kernelModule] of
    Right (jar, stats) -> BS.writeFile j1 jar >> BS.writeFile j2 jar >> putStrLn ("CLASSES " ++ show (bcsClasses stats))
    Left err -> error err
  ("lib" : j1 : _) -> case compileBootArchiveToJar [kernelModule] of
    Right (jar, _) -> BS.writeFile j1 jar
    Left err -> error err
  ("bad" : _) -> case verifyStoredBridgeClasses [ZipEntryRaw "bridge/rt/Bad.class" 0 (crc32 badBytes) 10 badBytes] of
    Left err -> putStrLn ("REFUSED " ++ err)
    Right _ -> putStrLn "ACCEPTED-BAD"
  _ -> error "mode"
'''

PROBE = r'''
import java.io.*; import java.net.*; import java.util.*; import java.util.jar.*;
public class Probe {
  public static void main(String[] a) throws Exception {
    JarFile jar = new JarFile(a[0]); int ok = 0;
    URLClassLoader cl = new URLClassLoader(new URL[]{new File(a[0]).toURI().toURL()});
    Enumeration<JarEntry> es = jar.entries();
    while (es.hasMoreElements()) { String n = es.nextElement().getName();
      if (n.endsWith(".class")) { Class.forName(n.substring(0, n.length()-6).replace('/', '.'), false, cl); ok++; } }
    System.out.println("PROBE ok=" + ok);
  }
}
'''
def find_java() -> Path:
    for cand in sorted(Path("/nix/store").glob("*temurin-bin-25*/bin/java")):
        if cand.is_file():
            return cand
    raise FileNotFoundError("Temurin 25 java not found in /nix/store")


class BootJarTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_java()
        SCRATCH.mkdir(parents=True, exist_ok=True)
        src = SCRATCH / "BootJarDriver.hs"
        src.write_text(DRIVER, encoding="utf-8")
        cls.driver = SCRATCH / "boot-jar-driver"
        cmd = [PINNED_GHC, "--make", "-j4", "-O1", "-Wall", "-Werror", "-threaded",
               "-hide-all-packages", "-package", "base", "-package", "bytestring",
               "-package", "containers", "-package", "directory", "-package", "filepath",
               "-package", "process", "-inative-hs/mstg", "-inative-hs/codegen",
               "-inative-hs/driver", "-inative-hs/jstg", "-inative-hs/plan",
               str(src), "-outputdir", str(SCRATCH / "obj"), "-o", str(cls.driver)]
        subprocess.run(cmd, cwd=ROOT, check=True, capture_output=True, text=True, timeout=2700)
        cls.jar = SCRATCH / "GhcJvmPure.Boot.jar"
        cls.jar2 = SCRATCH / "GhcJvmPure.Boot2.jar"
        out = subprocess.run([str(cls.driver), "good", str(cls.jar), str(cls.jar2)],
                             check=True, capture_output=True, text=True, timeout=300)
        cls.classes = int(out.stdout.split()[1])

    def run_driver(self, *args: str) -> subprocess.CompletedProcess:
        return subprocess.run([str(self.driver), *args], check=True,
                              capture_output=True, text=True, timeout=300)

    def test_positive_executable_jar_deterministic_and_sorted(self) -> None:
        self.assertEqual(self.jar.read_bytes(), self.jar2.read_bytes())
        with zipfile.ZipFile(self.jar) as zf:
            names = zf.namelist()
            self.assertEqual(names[0], "META-INF/MANIFEST.MF")
            self.assertEqual(names[1:], sorted(names[1:]))
            self.assertIn("bridge/rt/BootVerifier.class", names)
            manifest = zf.read("META-INF/MANIFEST.MF").decode()
        self.assertIn("Main-Class: bridge.rt.BootVerifier", manifest)
        self.assertEqual(sum(n.endswith(".class") for n in names), self.classes + 1)

    def test_positive_hotspot_verify_all_runnable_jar(self) -> None:
        run = subprocess.run([str(self.java), "-Xverify:all", "-jar", str(self.jar), str(self.jar)],
                             capture_output=True, text=True, timeout=300)
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        self.assertIn(f"BOOT-VERIFY ok={self.classes + 1}", run.stdout)
        self.assertIn("BOOT-VERIFY fail=0", run.stdout)
        probe_src = SCRATCH / "Probe.java"
        probe_src.write_text(PROBE, encoding="utf-8")
        probe_dir = cached_javac([probe_src], javac_bin=str(self.java).replace("/java", "/javac"))
        probe = subprocess.run([str(self.java), "-Xverify:all", "-cp", str(probe_dir), "Probe", str(self.jar)],
                               capture_output=True, text=True, timeout=300)
        self.assertEqual(probe.returncode, 0, probe.stderr[-2000:])
        self.assertIn(f"PROBE ok={self.classes + 1}", probe.stdout)

    def test_negative_corrupt_bridge_class_refused(self) -> None:
        out = self.run_driver("bad")
        self.assertIn("REFUSED", out.stdout)
        self.assertIn("emit-verify", out.stdout)
        self.assertNotIn("ACCEPTED-BAD", out.stdout)

    def test_regression_executable_manifest_vs_library_jar(self) -> None:
        # Pre-fix: compileBootDocsToJar packed with no Main-Class and no
        # emission gate. The executable variant must carry Main-Class
        # while the library jar stays manifest-free of it.
        lib = SCRATCH / "GhcJvmPure.Boot.lib.jar"
        self.run_driver("lib", str(lib))
        with zipfile.ZipFile(lib) as zf:
            lib_names = zf.namelist()
            lib_manifest = zf.read("META-INF/MANIFEST.MF").decode() if "META-INF/MANIFEST.MF" in lib_names else ""
        self.assertNotIn("Main-Class", lib_manifest)
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class: bridge.rt.BootVerifier",
                          zf.read("META-INF/MANIFEST.MF").decode())


if __name__ == "__main__":
    unittest.main()
