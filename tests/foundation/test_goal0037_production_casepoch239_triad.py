#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for the production INV-COMP-008 cache epoch (casepoch239).

Regression: before this slice every .pkg-cas key derivation omitted
the external ghc-jvm-link schema, so entries keyed at link v2 stayed
reachable after the v2->v3 bump. The probe below derives the real
PkgCasHash/PkgCasWriter/PkgCasReader keys; Python recomputes both
the exact pre-fix (old-domain, no link leg) and the new formulas.
Pre-fix the probe equals the old values (regression fails); post-fix
it must equal only the new ghc-jvm-link/3 formulas.
Positive (+): derivation is deterministic, dependency-order free,
and source edits still drift the key (under the new formula).
Negative (-): empty epoch inputs refuse (NOTHING) and a bundle key
over an unbound fingerprint refuses (LEFT); old domains are absent
from the production sources. No build beyond the standalone probe.
"""
from __future__ import annotations
import hashlib, os, re, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
LINK = b"ghc-jvm-link/3"
SCHEMA_TAG = b"pkg-cas-schema-v1:GHCPKGC1:way1:128:64:64:128"
SRC = b"module Main where\nmain = 1\n"
DEPS = [bytes([0x22]) * 32, bytes([0x11]) * 32]  # deliberately unsorted
PROBE_HS = """module Main (main) where
import qualified Data.ByteString as B
import PkgCasFormat (utf8Encode)
import PkgCasHash (casEpochHash, toHexLower)
import PkgCasReader (CasKeyProfile (..), casKeyProfileHash)
import PkgCasWriter (CasFingerprint (..), casBundleKey, casSourceKey, mkCasFingerprintWithProfile)
main :: IO ()
main = do
  let prof = CasKeyProfile "aarch64-apple-darwin" "ghc-jvm-rts-0.4-draft" 2
      comps = [B.replicate 32 0xAA, B.replicate 32 0xBB, B.replicate 32 0xCC]
      src = utf8Encode "module Main where\\nmain = 1\\n"
      depA = B.replicate 32 0x11
      depB = B.replicate 32 0x22
      shown = maybe "NOTHING" toHexLower
      arts = [("jvm", B.empty), ("llvm", B.empty), ("clr", B.empty), ("wasmgc", B.empty)]
  case mkCasFingerprintWithProfile "compiler-x" "rts-x" "codegen-x" prof of
    Left e -> putStrLn ("FATAL " ++ e)
    Right fp -> do
      putStrLn ("EPOCH " ++ shown (casEpochHash 2 comps))
      putStrLn ("EPOCHEMPTY " ++ shown (casEpochHash 2 []))
      putStrLn ("EPOCHEMPTYCOMP " ++ shown (casEpochHash 2 [B.empty]))
      putStrLn ("KEY " ++ toHexLower (casSourceKey fp "Main" src [depB, depA]))
      putStrLn ("KEYREV " ++ toHexLower (casSourceKey fp "Main" src [depA, depB]))
      putStrLn ("KEYDRIFT " ++ toHexLower (casSourceKey fp "Main" (src `B.append` utf8Encode "x") [depB, depA]))
      putStrLn ("PROFILE " ++ toHexLower (casKeyProfileHash prof))
      putStrLn ("BUNDLE " ++ either ("LEFT " ++) toHexLower (casBundleKey fp "Main" src [depB, depA] arts))
      putStrLn ("BUNDLEBAD " ++ either ("LEFT " ++) toHexLower (casBundleKey fp { cfCompiler = B.replicate 32 0 } "Main" src [depB, depA] arts))
"""
def lp(b): return struct.pack("<Q", len(b)) + b
def u32(n): return struct.pack("<I", n)
def H(b): return hashlib.sha256(b).digest()
TRIPLE = H(b"target-triple/" + lp(b"aarch64-apple-darwin"))
RTSABI = H(b"rts-abi/" + lp(b"ghc-jvm-rts-0.4-draft"))
FPB = b"".join(lp(x) for x in [H(b"compiler-x"), H(b"rts-x"), H(b"codegen-x"), TRIPLE, RTSABI, bytes([2])])
COMPS = [bytes([0xAA]) * 32, bytes([0xBB]) * 32, bytes([0xCC]) * 32]
def epoch(link_leg):
    body = b"pkg-cas-epoch/2" if link_leg else b"pkg-cas-epoch/1"
    mid = (lp(LINK) + u32(3)) if link_leg else b""
    return H(body + lp(SCHEMA_TAG) + u32(1) + mid + lp(b"pkg-cas-opt/1:2")
             + b"".join(lp(c) for c in COMPS)).hex()
def source_key(domain, link_leg, src=SRC):
    mid = (lp(LINK) + u32(3)) if link_leg else b""
    return H(domain + FPB + SCHEMA_TAG + u32(1) + mid + lp(b"Main") + lp(src)
             + b"".join(lp(d) for d in sorted(DEPS))).hex()
def bundle_key(domain, link_leg):
    mid = (lp(LINK) + u32(3)) if link_leg else b""
    tgts = b"".join(lp(t) for t in [b"jvm", b"llvm", b"clr", b"wasmgc"])
    return H(domain + FPB + SCHEMA_TAG + u32(1) + mid + lp(b"Main") + lp(SRC)
             + b"".join(lp(d) for d in sorted(DEPS)) + tgts).hex()
def profile(link_leg):
    if link_leg:
        return H(b"pkg-cas-profile/2" + lp(TRIPLE) + lp(RTSABI) + bytes([2]) + lp(LINK) + u32(3)).hex()
    return H(b"pkg-cas-profile/1" + lp(TRIPLE) + lp(RTSABI) + bytes([2])).hex()
class Casepoch239TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-casepoch239-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists",
               "-Wno-name-shadowing", "-cpp", f"-i{ROOT}/native-hs/mstg",
               "-package", "base", "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath", "-package", "unix",
               "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0:
            raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe")], cwd=work, timeout=60, capture_output=True, text=True)
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.vals = dict(line.split(" ", 1) for line in out.stdout.splitlines() if " " in line)
    def test_regression_pre_v3_keys_invalidated(self):
        v = self.vals
        self.assertEqual(v["EPOCH"], epoch(True)); self.assertNotEqual(v["EPOCH"], epoch(False))
        self.assertEqual(v["KEY"], source_key(b"pkg-cas-key/3", True))
        self.assertNotEqual(v["KEY"], source_key(b"pkg-cas-key/2", False))
        self.assertEqual(v["BUNDLE"], bundle_key(b"pkg-cas-bundle/3", True))
        self.assertNotEqual(v["BUNDLE"], bundle_key(b"pkg-cas-bundle/2", False))
        self.assertEqual(v["PROFILE"], profile(True)); self.assertNotEqual(v["PROFILE"], profile(False))
    def test_regression_source_contract_link3_present_old_domains_absent(self):
        fmt = (ROOT / "native-hs/mstg/PkgCasFormat.hs").read_text(encoding="utf-8")
        self.assertIn("pkgCasLinkSchemaVersion = 3", fmt)
        self.assertIn('"ghc-jvm-link/3"', fmt)
        for name, old, new in [("PkgCasHash.hs", '"pkg-cas-epoch/1"', '"pkg-cas-epoch/2"'),
                               ("PkgCasWriter.hs", '"pkg-cas-key/2"', '"pkg-cas-key/3"'),
                               ("PkgCasWriter.hs", '"pkg-cas-bundle/2"', '"pkg-cas-bundle/3"'),
                               ("PkgCasReader.hs", '"pkg-cas-profile/1"', '"pkg-cas-profile/2"')]:
            src = (ROOT / "native-hs/mstg" / name).read_text(encoding="utf-8")
            with self.subTest(file=name, domain=old):
                self.assertNotIn(old, src); self.assertIn(new, src)
                self.assertIn("pkgCasLinkFormatTag", src); self.assertIn("pkgCasLinkSchemaVersion", src)
    def test_positive_deterministic_and_source_sensitive(self):
        v = self.vals
        self.assertEqual(v["KEY"], v["KEYREV"])  # dep order is canonicalised away
        self.assertEqual(v["KEYDRIFT"], source_key(b"pkg-cas-key/3", True, SRC + b"x"))
        self.assertNotEqual(v["KEY"], v["KEYDRIFT"])
        for k in ("EPOCH", "KEY", "PROFILE", "BUNDLE"):
            self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", v[k]), f"{k} not a sha256 hex key: {v[k]!r}")
    def test_negative_empty_epoch_and_unbound_fingerprint_refused(self):
        v = self.vals
        self.assertEqual(v["EPOCHEMPTY"], "NOTHING")
        self.assertEqual(v["EPOCHEMPTYCOMP"], "NOTHING")
        self.assertTrue(v["BUNDLEBAD"].startswith("LEFT "), v["BUNDLEBAD"])
if __name__ == "__main__": unittest.main()
