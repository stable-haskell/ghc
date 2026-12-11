#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-g03): INV-COMP-008 fingerprint reuse tightening.
Regression: equal empty/truncated digests counted as matching fingerprints, so
empty wire stamps link-compatible, truncated-equal interfaces reused, empty
H_sem regenerated, and absent-interface modules with malformed cached
interfaces stayed in the reuse cone's untouched set. Fix: ArtifactAbi
link-compat + sameAbiLayers require well-formed 32-byte SHA256 digests;
AbiReusePlanner changed-interface cone, reuse/regen/forced-link gates fail
closed on malformed interface, H_sem, and epoch digests; driver plan-reuse
fails closed on unparseable modules and derives content digests.
Positive: valid identical/epoch-only stamps reuse and regen as before.
Negative: malformed (empty/truncated/oversized) fingerprints refuse/recompile.
Java cross-check: canonical JSON digest fields are exactly 64 hex chars."""
from __future__ import annotations
import glob, shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = ROOT / ".build" / "test-w288g03"
PROBE = r'''
module Main (main) where
import Control.Monad (when)
import qualified Data.ByteString as B
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import qualified ArtifactAbi as ABI
import qualified AbiReusePlanner as P
leg :: IORef Int -> String -> Bool -> IO ()
leg bad n b = putStrLn ((if b then "ok w288: " else "FAIL ") ++ n) >> when (not b) (modifyIORef' bad (+ 1))
tgt :: ABI.TargetProfileId
tgt = ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure
wire, calling, rts, ifaceOk :: B.ByteString
wire = ABI.wireSchemaHash "jstg-2.2"; calling = ABI.callingClosureHash ["closure:v1"]
rts = ABI.rtsPrimopHash ["rts:v1"]; ifaceOk = ABI.exportedInterfaceHash ["export:M"]
mkAbi :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> ABI.BackendPassEpoch -> ABI.ArtifactABI
mkAbi w c r i e = ABI.ArtifactABI tgt w c r i e
good :: ABI.ArtifactABI
good = mkAbi wire calling rts ifaceOk ABI.epochZero
mkCached :: P.ModuleId -> ABI.ArtifactABI -> P.CachedArtifact
mkCached m abi = P.CachedArtifact m abi (ABI.hashText ("hsem:" ++ m)) (ABI.hashText ("hmstg:" ++ m)) ABI.epochZero "old-bin"
mkStamp :: [(P.ModuleId, B.ByteString)] -> P.CompilerBuildStamp
mkStamp ic = P.CompilerBuildStamp "new-bin" tgt wire calling rts (Map.fromList ic) ABI.epochZero
isLeft :: Either ABI.AbiMismatch () -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
layerOf :: Either ABI.AbiMismatch () -> String
layerOf (Left m) = ABI.mismatchLayer m; layerOf (Right _) = "none"
act :: P.RebuildPlan -> P.ModuleId -> P.RebuildAction
act plan m = Map.findWithDefault (P.RefusedAbiMismatch "absent") m (P.rpActions plan)
main :: IO ()
main = do
  (outJson : _) <- getArgs
  bad <- newIORef 0
  -- Regression: equal malformed fingerprints must never read as a match.
  let emptyWire = good { ABI.abiWireSchemaHash = B.empty }
  leg bad "r-empty-wire-link" (layerOf (ABI.checkLinkCompatible emptyWire emptyWire) == "wireSchemaHash")
  leg bad "r-empty-layers" (not (ABI.sameAbiLayers emptyWire emptyWire))
  let truncIface = B.pack [1, 2, 3]
      badCached = mkCached "M" (good { ABI.abiExportedInterfaceHash = truncIface })
      truncStamp = mkStamp [("M", truncIface)]
  leg bad "r-trunc-iface-reuse" (act (P.planRebuild P.ModeReuseAbi truncStamp (Map.fromList [("M", badCached)]) P.emptyGraph) "M" == P.RecompileFromSource)
  leg bad "r-empty-hsem-regen" (act (P.planRebuild P.ModeRegenCodegen truncStamp (Map.fromList [("M", badCached { P.caHsem = B.empty })]) P.emptyGraph) "M" == P.RecompileFromSource)
  -- Positive: well-formed stamps behave exactly as before.
  let okCached = mkCached "M" good
      okStamp = mkStamp [("M", ifaceOk)]
  leg bad "p-link-identical" (ABI.checkLinkCompatible good good == Right ())
  leg bad "p-link-epoch-free" (ABI.checkLinkCompatible good (good { ABI.abiBackendEpoch = ABI.epochOf "pass-9" }) == Right ())
  leg bad "p-module-link" (ABI.checkModuleLinkCompatible good good == Right ())
  leg bad "p-reuse-identical" (act (P.planRebuild P.ModeReuseAbi okStamp (Map.fromList [("M", okCached)]) P.emptyGraph) "M" == P.ReuseCached)
  leg bad "p-regen-epoch-only" (act (P.planRebuild P.ModeRegenCodegen okStamp { P.cbBackendEpoch = ABI.epochOf "pass-9" } (Map.fromList [("M", okCached)]) P.emptyGraph) "M" == P.RegenBackendFromCachedMstg)
  leg bad "p-no-drift" (null (P.changedInterfaceModules okStamp (Map.fromList [("M", okCached)])))
  -- Negative: every malformed-fingerprint surface fails closed.
  leg bad "n-empty-iface-module-link" (layerOf (ABI.checkModuleLinkCompatible (good { ABI.abiExportedInterfaceHash = B.empty }) (good { ABI.abiExportedInterfaceHash = B.empty })) == "exportedInterfaceHash")
  leg bad "n-oversized-wire-link" (let big = B.replicate 33 7 in isLeft (ABI.checkLinkCompatible (good { ABI.abiWireSchemaHash = big }) (good { ABI.abiWireSchemaHash = big })))
  leg bad "n-absent-iface-malformed-cached" (Set.member "M" (P.changedInterfaceModules (mkStamp []) (Map.fromList [("M", badCached)])))
  leg bad "n-forced-empty-stamp-iface" (act (P.planForcedLink (mkStamp [("M", B.empty)]) (Map.fromList [("M", okCached)])) "M" == P.RefusedAbiMismatch "exportedInterfaceHash")
  leg bad "n-regen-malformed-epoch" (act (P.planRebuild P.ModeRegenCodegen okStamp (Map.fromList [("M", okCached { P.caBackendEpoch = ABI.BackendPassEpoch B.empty })]) P.emptyGraph) "M" == P.RecompileFromSource)
  createDirectoryIfMissing True (takeDir outJson)
  writeFile outJson (ABI.artifactAbiToJson good)
  n <- readIORef bad; when (n > 0) exitFailure
  where takeDir = reverse . dropWhile ('/' /=) . reverse
'''
JAVA = r'''
package w288; import java.nio.file.*; import java.util.regex.*;
public final class W288DigitsCheck {
  public static void main(String[] a) throws Exception {
    String s = Files.readString(Path.of(a[0])); boolean ok = true;
    for (String f : new String[]{"wire","calling","rts","interface","epoch"}) {
      Matcher m = Pattern.compile("\"" + f + "\":\"([0-9a-f]+)\"").matcher(s);
      if (!m.find() || m.group(1).length() != 64) { ok = false; System.out.println("BAD " + f); } }
    System.out.println(ok ? "JAVAOK" : "JAVABAD"); if (!ok) System.exit(1); } }
'''
def _run() -> str:
    BUILD.mkdir(parents=True, exist_ok=True); src = BUILD / "src"; src.mkdir(exist_ok=True)
    probe = src / "Probe.hs"; probe.parent.mkdir(parents=True, exist_ok=True); probe.write_text(PROBE, encoding="utf-8")
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    ghc = pin if Path(pin).is_file() else (shutil.which("ghc") or "ghc")
    cmd = [ghc, "--make", "-O1", "-Wall", "-Werror", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath",
           "-inative-hs/mstg", "-inative-hs/jstg", str(probe), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "probe")]
    iconv = next((p for p in glob.glob("/nix/store/*libiconv-*/lib") if Path(p).is_dir()), None)
    if iconv: cmd.append("-optl-L" + iconv)
    p = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    jf = src / "W288DigitsCheck.java"; jf.write_text(JAVA, encoding="utf-8")
    jdir = cached_javac([jf])
    json_path = BUILD / "stamp.json"
    p = subprocess.run([str(BUILD / "probe"), str(json_path)], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    out = p.stdout + p.stderr
    if p.returncode == 0:
        j = subprocess.run([shutil.which("java") or "java", "-cp", str(jdir), "w288.W288DigitsCheck", str(json_path)],
                           capture_output=True, text=True, timeout=120)
        out += "\nok w288: p-java-digits\n" if j.returncode == 0 and "JAVAOK" in j.stdout else "\nFAIL w288: p-java-digits " + j.stdout + j.stderr
    return out
class ArtifactAbiReuseTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run(); m = ROOT / "native-hs/mstg"
        cls.abi = (m / "ArtifactAbi.hs").read_text(); cls.planner = (m / "AbiReusePlanner.hs").read_text()
        cls.driver = (m / "ArtifactAbiDriver.hs").read_text()
    def test_regression_malformed_fingerprints(self) -> None:
        for leg in ("r-empty-wire-link", "r-empty-layers", "r-trunc-iface-reuse", "r-empty-hsem-regen"):
            self.assertIn("ok w288: " + leg, self.out, self.out)
        self.assertIn("validSha256Digest", self.abi); self.assertIn("malformed SHA256 fingerprint", self.abi)
    def test_positive(self) -> None:
        for leg in ("p-link-identical", "p-link-epoch-free", "p-module-link", "p-reuse-identical", "p-regen-epoch-only", "p-no-drift", "p-java-digits"):
            self.assertIn("ok w288: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-empty-iface-module-link", "n-oversized-wire-link", "n-absent-iface-malformed-cached", "n-forced-empty-stamp-iface", "n-regen-malformed-epoch"):
            self.assertIn("ok w288: " + leg, self.out, leg)
        self.assertIn("interfaceDigestValid", self.planner); self.assertIn("sccDigestsOf", self.driver)
        lines = Path(__file__).read_text().splitlines()
        self.assertLessEqual(len(lines), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
