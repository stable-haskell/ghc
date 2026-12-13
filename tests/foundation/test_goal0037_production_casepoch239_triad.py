#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for the production INV-COMP-008 cache epoch (casepoch239).

Regression: .pkg-cas keys omitted the ghc-jvm-link schema (link v2
entries stayed reachable after v3), and the automatic store doors
keyed on version labels plus an optional caller epoch only, so
entries stored under an older compiler/RTS/toolchain artifact set
stayed reachable within schema v3. The probe derives the real
PkgCasHash/PkgCasWriter/PkgCasReader keys and exercises a real
storeCasModule/loadCasModule stale-store path over live artifact
files; Python recomputes the exact pre-fix and new formulas.
Pre-fix the probe equals the old values / lacks the live binding.
Positive (+): deterministic, dependency- and artifact-order free,
source-sensitive. Negative (-): empty epoch, unbound fingerprint,
and empty/duplicate/malformed/unreadable live-artifact sets refuse;
old domains absent from sources. Standalone probe build only.
"""
from __future__ import annotations
import hashlib, os, re, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
LINK = b"ghc-jvm-link/3"; SCHEMA_TAG = b"pkg-cas-schema-v1:GHCPKGC1:v1:way1:128:64:64:128"
SRC = b"module Main where\nmain = 1\n"; DEPS = [bytes([0x22]) * 32, bytes([0x11]) * 32]  # deliberately unsorted
PROBE_HS = """module Main (main) where
import qualified Data.ByteString as B
import PkgCasFormat (ModuleSpec (..), NsTag (NsValue), PkgCasUnit (..), SccKind (KindValue), SccSpec (..), utf8Encode, visExported)
import PkgCasHash (casEpochHash, sha256, toHexLower)
import PkgCasReader (CasKeyProfile (..), casKeyProfileHash)
import Data.List (intercalate)
import PkgCasWriter (CasFingerprint (..), CasLoaded (..), CasStoreResult (..), bindLiveArtifacts, casBundleKey, casSourceKey, discoverJvmArtifacts, liveArtifactDigests, liveCasFingerprint, loadCasModule, mkCasFingerprintWithProfile, storeCasModule)
import System.Directory (createDirectoryIfMissing)
import System.Environment (setEnv, unsetEnv)
main :: IO ()
main = do
  let { prof = CasKeyProfile "aarch64-apple-darwin" "ghc-jvm-rts-0.4-draft" 2; comps = [B.replicate 32 0xAA, B.replicate 32 0xBB, B.replicate 32 0xCC]; src = utf8Encode "module Main where\\nmain = 1\\n"; depA = B.replicate 32 0x11; depB = B.replicate 32 0x22; shown = maybe "NOTHING" toHexLower; arts = [("jvm", B.empty), ("llvm", B.empty), ("clr", B.empty), ("wasmgc", B.empty)] }
  case mkCasFingerprintWithProfile "compiler-x" "rts-x" "codegen-x" prof of
    Left e -> putStrLn ("FATAL " ++ e)
    Right fp -> do
      putStrLn ("EPOCH " ++ shown (casEpochHash 2 comps)); putStrLn ("EPOCHEMPTY " ++ shown (casEpochHash 2 [])); putStrLn ("EPOCHEMPTYCOMP " ++ shown (casEpochHash 2 [B.empty]))
      putStrLn ("KEY " ++ toHexLower (casSourceKey fp "Main" src [depB, depA])); putStrLn ("KEYREV " ++ toHexLower (casSourceKey fp "Main" src [depA, depB])); putStrLn ("KEYDRIFT " ++ toHexLower (casSourceKey fp "Main" (src `B.append` utf8Encode "x") [depB, depA]))
      putStrLn ("PROFILE " ++ toHexLower (casKeyProfileHash prof)); putStrLn ("BUNDLE " ++ either ("LEFT " ++) toHexLower (casBundleKey fp "Main" src [depB, depA] arts)); putStrLn ("BUNDLEBAD " ++ either ("LEFT " ++) toHexLower (casBundleKey fp { cfCompiler = B.replicate 32 0 } "Main" src [depB, depA] arts))
      B.writeFile "compiler-v1.bin" (utf8Encode "compiler-v1"); B.writeFile "compiler-v2.bin" (utf8Encode "compiler-v2"); B.writeFile "rts-v1.jar" (utf8Encode "rts-v1")
      let { live1 = liveCasFingerprint fp [("compiler/executable", "compiler-v1.bin"), ("rts/ghc-jvm-rts.jar", "rts-v1.jar")]; live2 = liveCasFingerprint fp [("compiler/executable", "compiler-v2.bin"), ("rts/ghc-jvm-rts.jar", "rts-v1.jar")]; liveRev = liveCasFingerprint fp [("rts/ghc-jvm-rts.jar", "rts-v1.jar"), ("compiler/executable", "compiler-v1.bin")]; liveRts = liveCasFingerprint fp [("compiler/executable", "compiler-v1.bin"), ("rts/ghc-jvm-rts.jar", "compiler-v2.bin")]
      ; bmstg = B.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00] `B.append` utf8Encode "payload"; scc = SccSpec { sccModPkg = "main", sccModName = "Main", sccOcc = "main", sccNs = NsValue, sccKind = KindValue, sccVis = visExported, sccHole = False, sccArity = 0, sccInline = 0, sccFixity = 0, sccSafe = 0, sccDemand = 0, sccCprTag = 0, sccRoles = [], sccBangs = [], sccPragFlags = 0, sccPragRefs = [], sccTypePayload = bmstg, sccUnfolding = bmstg, sccSem = sha256 (utf8Encode "main"), sccMstg = sha256 bmstg, sccDoc = Nothing }
      ; unitFor f = PkgCasUnit { puUnitId = "Main", puWireHash = cfCompiler f, puCallHash = cfCodegen f, puRtsHash = cfRts f, puIfaceHash = sha256 bmstg, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = False, puIndefinite = False, puModules = [ModuleSpec "main" "Main" 0 0 0], puSccs = [scc], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }; loadWith mfp = case mfp of { Left e -> pure (Left e); Right f -> loadCasModule "store" f "Main" src [] } }
      f1 <- live1; f2 <- live2; fR <- liveRev; fRts <- liveRts
      putStrLn ("LIVEKEY " ++ either ("LEFT " ++) (\\f -> toHexLower (casSourceKey f "Main" src [])) f1); putStrLn ("LIVEREV " ++ either ("LEFT " ++) (\\f -> toHexLower (casSourceKey f "Main" src [])) fR)
      negDig <- liveArtifactDigests [("compiler/executable", "no-such-file.bin")]; putStrLn ("NEGDIG " ++ either id (const "OKBAD") negDig); putStrLn ("NEGBIND " ++ either id (const "OKBAD") (bindLiveArtifacts fp []))
      putStrLn ("NEGROLE " ++ either id (const "OKBAD") (bindLiveArtifacts fp [("bogus/x", B.replicate 32 7)])); putStrLn ("NEGDUP " ++ either id (const "OKBAD") (bindLiveArtifacts fp [("compiler/x", B.replicate 32 7), ("compiler/x", B.replicate 32 9)])); putStrLn ("NEGEMPTYDIG " ++ either id (const "OKBAD") (bindLiveArtifacts fp [("compiler/x", B.empty)]))
      negLive <- liveCasFingerprint fp []; putStrLn ("NEGLIVE " ++ either id (const "OKBAD") negLive)
      case f1 of
        Left e -> putStrLn ("LIVEFATAL " ++ e)
        Right g1 -> do
          stored <- storeCasModule "store" g1 "Main" src [] bmstg (utf8Encode "hi") (unitFor g1); putStrLn ("STORED " ++ either (const "LEFT") csrKeyHex stored)
          hit <- loadCasModule "store" g1 "Main" src []; putStrLn ("HIT " ++ either id (\\cl -> if clBmstg cl == bmstg then "OK" else "BAD") hit)
          stale <- loadWith f2; putStrLn ("STALE " ++ either id (const "HITBAD") stale); staleR <- loadWith fRts; putStrLn ("STALERTS " ++ either id (const "HITBAD") staleR)
      mapM_ unsetEnv ["GHC_JVM_RTS_CLASSES", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_VALIDATOR_JAR"]
      mapM_ (createDirectoryIfMissing True) ["prefix/bin", "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts", "prefix/libexec/ghc-jvm/deps", "prefix/libexec/ghc-jvm/jvm", "override/ghcjvm/rts"]
      B.writeFile "prefix/bin/ghc" (utf8Encode "exe-v1"); B.writeFile "prefix/bin/ghc-jvm-rts.jar" (utf8Encode "rts-jar-v1"); B.writeFile "prefix/libexec/ghc-jvm/boot.jar" (utf8Encode "boot-v1"); B.writeFile "prefix/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar" (utf8Encode "bcprov-v1"); B.writeFile "prefix/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar" (utf8Encode "validator-v1"); B.writeFile "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts/JarMain.class" (utf8Encode "jarmain-v1"); B.writeFile "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts/Linker.class" (utf8Encode "linker-v1"); B.writeFile "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts/Loader.class" (utf8Encode "loader-v1"); B.writeFile "override/ghcjvm/rts/JarMain.class" (utf8Encode "jarmain-ovr"); B.writeFile "override/ghcjvm/rts/Linker.class" (utf8Encode "linker-ovr")
      let discKey rowsE = case rowsE of { Left e -> pure ("LEFT " ++ e); Right rs -> do { fE <- liveCasFingerprint fp (("compiler/executable", "prefix/bin/ghc") : rs); pure (either ("LEFT " ++) (\\f -> toHexLower (casSourceKey f "Main" src [])) fE) } }
      disc1 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DISC1 " ++ either id (intercalate "," . map fst) disc1); putStrLn ("DISCPATHS " ++ either id (intercalate "," . map snd) disc1); dk1 <- discKey disc1; putStrLn ("DISCKEY1 " ++ dk1)
      B.writeFile "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts/Linker.class" (utf8Encode "linker-v2-mutated")
      disc2 <- discoverJvmArtifacts "prefix/bin/ghc"; dk2 <- discKey disc2; putStrLn ("DISCKEY2 " ++ dk2)
      setEnv "GHC_JVM_RTS_CLASSES" "override"; disc3 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DISC3PATHS " ++ either id (intercalate "," . map snd) disc3); dk3 <- discKey disc3; putStrLn ("DISCKEY3 " ++ dk3)
      setEnv "GHC_JVM_RTS_CLASSES" "definitely-missing-rts-dir"; dn1 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DNEGMISSING " ++ either id (const "OKBAD") dn1)
      setEnv "GHC_JVM_RTS_CLASSES" "prefix/bin/ghc"; dn2 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DNEGFILE " ++ either id (const "OKBAD") dn2)
      setEnv "GHC_JVM_RTS_CLASSES" "linktree"; dn3 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DNEGLINK " ++ either id (const "OKBAD") dn3)
      unsetEnv "GHC_JVM_RTS_CLASSES"; setEnv "GHC_JVM_PRODUCTION_BOOT_JAR" "missing-boot.jar"; dn4 <- discoverJvmArtifacts "prefix/bin/ghc"; putStrLn ("DNEGBOOT " ++ either id (const "OKBAD") dn4); unsetEnv "GHC_JVM_PRODUCTION_BOOT_JAR"
"""
def lp(b): return struct.pack("<Q", len(b)) + b
def u32(n): return struct.pack("<I", n)
def H(b): return hashlib.sha256(b).digest()
TRIPLE = H(b"target-triple/" + lp(b"aarch64-apple-darwin")); RTSABI = H(b"rts-abi/" + lp(b"ghc-jvm-rts-0.4-draft"))
FPB = b"".join(lp(x) for x in [H(b"compiler-x"), H(b"rts-x"), H(b"codegen-x"), TRIPLE, RTSABI, bytes([2])]); COMPS = [bytes([0xAA]) * 32, bytes([0xBB]) * 32, bytes([0xCC]) * 32]
def epoch(link_leg):
    return H((b"pkg-cas-epoch/2" if link_leg else b"pkg-cas-epoch/1") + lp(SCHEMA_TAG) + u32(1) + ((lp(LINK) + u32(3)) if link_leg else b"") + lp(b"pkg-cas-opt/1:2") + b"".join(lp(c) for c in COMPS)).hex()
def source_key(domain, link_leg, src=SRC):
    return H(domain + FPB + SCHEMA_TAG + u32(1) + ((lp(LINK) + u32(3)) if link_leg else b"") + lp(b"Main") + lp(src) + b"".join(lp(d) for d in sorted(DEPS))).hex()
def bundle_key(domain, link_leg):
    return H(domain + FPB + SCHEMA_TAG + u32(1) + ((lp(LINK) + u32(3)) if link_leg else b"") + lp(b"Main") + lp(SRC) + b"".join(lp(d) for d in sorted(DEPS)) + b"".join(lp(t) for t in [b"jvm", b"llvm", b"clr", b"wasmgc"])).hex()
def profile(link_leg):
    return H((b"pkg-cas-profile/2" + lp(TRIPLE) + lp(RTSABI) + bytes([2]) + lp(LINK) + u32(3)) if link_leg else (b"pkg-cas-profile/1" + lp(TRIPLE) + lp(RTSABI) + bytes([2]))).hex()
class Casepoch239TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-casepoch239-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8"); (work / "linktree/ghcjvm/rts").mkdir(parents=True); (work / "linktree/ghcjvm/rts/JarMain.class").write_text("jarmain-link\n", encoding="utf-8"); os.symlink("JarMain.class", work / "linktree/ghcjvm/rts/Evil.class")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing", "-cpp", f"-i{ROOT}/native-hs/mstg", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "unix", "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True, env={k: v for k, v in os.environ.items() if k not in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_VALIDATOR_JAR")})
        if res.returncode != 0:
            raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe")], cwd=work, timeout=60, capture_output=True, text=True, env={k: v for k, v in os.environ.items() if k not in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_VALIDATOR_JAR")})
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.vals = dict(line.split(" ", 1) for line in out.stdout.splitlines() if " " in line)
    def test_regression_pre_v3_keys_invalidated(self):
        v = self.vals
        self.assertEqual(v["EPOCH"], epoch(True)); self.assertNotEqual(v["EPOCH"], epoch(False))
        self.assertEqual(v["KEY"], source_key(b"pkg-cas-key/3", True)); self.assertNotEqual(v["KEY"], source_key(b"pkg-cas-key/2", False))
        self.assertEqual(v["BUNDLE"], bundle_key(b"pkg-cas-bundle/3", True)); self.assertNotEqual(v["BUNDLE"], bundle_key(b"pkg-cas-bundle/2", False))
        self.assertEqual(v["PROFILE"], profile(True)); self.assertNotEqual(v["PROFILE"], profile(False))
    def test_regression_source_contract_link3_present_old_domains_absent(self):
        fmt = (ROOT / "native-hs/mstg/PkgCasFormat.hs").read_text(encoding="utf-8")
        self.assertIn("pkgCasLinkSchemaVersion = 3", fmt); self.assertIn('"ghc-jvm-link/3"', fmt); self.assertEqual(SCHEMA_TAG, bytes(int(x, 16) for x in re.findall(r"0x[0-9a-fA-F]+", re.search(r"pkgCasSchemaTag = B\.pack\s*\[(.*?)\]", fmt, re.S).group(1))))
        for name, old, new in [("PkgCasHash.hs", '"pkg-cas-epoch/1"', '"pkg-cas-epoch/2"'), ("PkgCasWriter.hs", '"pkg-cas-key/2"', '"pkg-cas-key/3"'), ("PkgCasWriter.hs", '"pkg-cas-bundle/2"', '"pkg-cas-bundle/3"'), ("PkgCasReader.hs", '"pkg-cas-profile/1"', '"pkg-cas-profile/2"')]:
            src = (ROOT / "native-hs/mstg" / name).read_text(encoding="utf-8")
            with self.subTest(file=name, domain=old):
                self.assertNotIn(old, src); self.assertIn(new, src); self.assertIn("pkgCasLinkFormatTag", src); self.assertIn("pkgCasLinkSchemaVersion", src)
    def test_positive_deterministic_and_source_sensitive(self):
        v = self.vals
        self.assertEqual(v["KEY"], v["KEYREV"])  # dep order is canonicalised away
        self.assertEqual(v["KEYDRIFT"], source_key(b"pkg-cas-key/3", True, SRC + b"x")); self.assertNotEqual(v["KEY"], v["KEYDRIFT"])
        for k in ("EPOCH", "KEY", "PROFILE", "BUNDLE"):
            self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", v[k]), f"{k} not a sha256 hex key: {v[k]!r}")
    def test_negative_empty_epoch_and_unbound_fingerprint_refused(self):
        v = self.vals
        self.assertEqual(v["EPOCHEMPTY"], "NOTHING"); self.assertEqual(v["EPOCHEMPTYCOMP"], "NOTHING"); self.assertTrue(v["BUNDLEBAD"].startswith("LEFT "), v["BUNDLEBAD"])
    def test_regression_stale_store_unreachable_after_artifact_change(self):
        v = self.vals  # stored under live compiler-v1+rts-v1 artifacts
        self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", v["STORED"]), v["STORED"]); self.assertEqual(v["HIT"], "OK")  # same live artifacts still hit
        self.assertTrue(v["STALE"].startswith("cas-miss:"), v["STALE"]); self.assertTrue(v["STALERTS"].startswith("cas-miss:"), v["STALERTS"])  # drift misses, never serves
    def test_positive_live_binding_order_free_and_wired(self):
        v = self.vals
        self.assertEqual(v["LIVEKEY"], v["LIVEREV"])  # artifact list order is canonicalised away
        self.assertNotEqual(v["LIVEKEY"], v["KEY"])  # live digests move the key off the label-only derivation
        for name in ("UnifiedInTreePipeline.hs", "InTreeMstgPipeline.hs"):
            src = (ROOT / "native-hs/mstg" / name).read_text(encoding="utf-8")
            self.assertIn("liveCasFingerprint", src); self.assertIn("getExecutablePath", src)
        self.assertIn("lookupUnifiedModule", (ROOT / "native-hs/mstg/UnifiedInTreePipeline.hs").read_text(encoding="utf-8"))
    def test_regression_installed_rts_mutation_drifts_discovery_key(self):
        v = self.vals; names = v["DISC1"].split(",")
        self.assertEqual(set(names), {"rts/ghcjvm/rts/JarMain.class", "rts/ghcjvm/rts/Linker.class", "rts/ghcjvm/rts/Loader.class", "rts/boot-archive", "rts/bcprov-archive", "rts/validator-archive", "rts/ghc-jvm-rts.jar"})
        self.assertFalse(any(n.startswith("compiler/") for n in names)); self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", v["DISCKEY1"])); self.assertNotEqual(v["DISCKEY2"], v["DISCKEY1"])  # only Linker.class changed; pre-fix jar probing left keys equal
        for name in ("UnifiedInTreePipeline.hs", "InTreeMstgPipeline.hs"):
            pipe = (ROOT / "native-hs/mstg" / name).read_text(encoding="utf-8"); self.assertIn("discoverJvmArtifacts exe", pipe); self.assertNotIn("discoverRtsJar exe", pipe)
    def test_positive_overridden_rts_tree_resolved(self):
        v = self.vals; self.assertNotEqual(v["DISCKEY3"], v["DISCKEY1"]); self.assertIn("override", v["DISC3PATHS"]); self.assertIn("rts-classes", v["DISCPATHS"])
    def test_negative_discovery_refusals(self):
        v = self.vals
        for k in ("DNEGMISSING", "DNEGFILE", "DNEGLINK", "DNEGBOOT"): self.assertTrue(v[k].startswith("cas-refuse:"), f"{k}={v[k]!r}")
        self.assertIn("Evil.class", v["DNEGLINK"]); self.assertIn("definitely-missing-rts-dir", v["DNEGMISSING"])
    def test_negative_live_artifact_refusals(self):
        v = self.vals
        for k in ("NEGDIG", "NEGBIND", "NEGROLE", "NEGDUP", "NEGEMPTYDIG", "NEGLIVE"):
            self.assertTrue(v[k].startswith("cas-refuse:"), f"{k}={v[k]!r}")
if __name__ == "__main__": unittest.main()
