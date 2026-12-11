# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w278-s6d): -O0/-O1/-O2 CAS cache isolation.

Regression: ``parsePipeArgs`` refused every ``-O`` flag, tiered CAS
keys did not exist (``casEpochKey`` binds fingerprint+target+bytes
only, and a caller fingerprint may pin opt level 0), and
``DriverIncrementalBuild`` reused a previous closure for any argv,
so an -O0 output could serve an -O2 build. Fix: ``OptTier`` in
``UnifiedMstgPhasePipe`` (``-O`` flags select pass tiers; epoch and
DAG keys bind the tier in target and ``cfOptLevel``) and
``BuildOptTier`` in ``DriverIncrementalBuild`` (explicit tiers never
reuse an untagged receipt; ``TieredClosure`` reuses only same-tier).

Positive (+): each tier parses to its selection, keys differ across
tiers and are deterministic within a tier, same-tier hits, switched
tier cleanly rebuilds, tiered verify passes. Negative (-): -O3 /
-Ofast refuse, cross-tier lookup/probe misses, forged tier refuses,
unsupported tier argv refuses at the cli stage.
"""
from __future__ import annotations
import re, shutil, subprocess, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
PIPE = REPO / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
DRV = REPO / "native-hs/driver/DriverIncrementalBuild.hs"
STRICT = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
          "-Wmissing-export-lists"]
PROBE = r"""
module Main (main) where
import Data.Either (isLeft)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import DriverClosure (closeDriverPlan)
import DriverIncrementalBuild
import InTreeMstgPipeline
import MstgAst (MstgModule (..))
import PkgCasWriter (CasFingerprint, mkCasFingerprint)
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))
import UnifiedMstgPhasePipe
chk :: Eq a => String -> a -> a -> IO Bool
chk n a b = do
  putStrLn (n ++ " " ++ show (a == b)); pure (a == b)
mm :: MstgModule
mm = MstgModule "u1" "Main" "jvm25" "3.0" [] [] [] [] [] []
fp :: CasFingerprint
fp = mkCasFingerprint "cc" "rts" "cg"
two :: [MstgInput]
two = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
deps :: [(String, [String])]
deps = [("Main", ["LibA"])]
job :: String -> UnifiedDriverPlan
job t = PlanCompileJob (CompilerJob BackendJvm [t, "--make", "Foo.hs"])
shape :: IncrementalBuild -> (Int, BuildOptTier, Int)
shape b = (length (ibReused b), ibOptTier b, maybe 0 (length . laModules . deArtifact) (ibEmitted b))
selOf :: [String] -> Either String (Maybe (Maybe [String]))
selOf args = fmap (poOptSel . fst) (parsePipeArgs args)
main :: IO ()
main = do
  let s0 = casInsertEpochOpt fp "jvm25" Opt0 emptyCasStore mm (BS.pack [1])
      k tier = casEpochKeyOpt fp "jvm25" tier mm
      dag0 = casStoreDagModulesOpt fp "jvm25" Opt0 emptyCasStore [mm]
      probeDag tier = fmap (\(ms, st) -> (length ms, casHits st, casMisses st)) (dag0 >>= \s -> casProbeDagOpt fp "jvm25" tier s [mm])
  rs <- sequence
    [ chk "keys-distinct" (k Opt0 /= k Opt1 && k Opt1 /= k Opt2 && k Opt0 /= k Opt2) True
    , chk "keys-deterministic" (k Opt2 == casEpochKeyOpt fp "jvm25" Opt2 mm && k Opt0 == casEpochKeyOpt fp "jvm25" Opt0 mm) True
    , chk "hit-same-tier" (casLookupEpochOpt fp "jvm25" Opt0 s0 mm) (Just (BS.pack [1]))
    , chk "miss-cross-tier" (casLookupEpochOpt fp "jvm25" Opt2 s0 mm) Nothing
    , chk "probe-cross-tier" (let (ms, st) = casProbeEpochOpt fp "jvm25" Opt2 s0 [mm] in (length ms, casHits st, casMisses st)) (1, 0, 1)
    , chk "probe-same-tier" (let (ms, st) = casProbeEpochOpt fp "jvm25" Opt0 s0 [mm] in (length ms, casHits st, casMisses st)) (0, 1, 0)
    , chk "dag-cross-tier" (probeDag Opt2) (Right (1, 0, 1))
    , chk "dag-same-tier" (probeDag Opt0) (Right (0, 1, 0))
    , chk "parse-O0" (selOf ["-O0", "M.mstg"]) (Right (Just (Just ["none"])))
    , chk "parse-O1" (selOf ["-O1", "M.mstg"]) (Right (Just (Just ["peephole"])))
    , chk "parse-O2" (selOf ["-O2", "M.mstg"]) (Right (Just Nothing))
    , chk "parse-bare-O" (fmap optTierOfSelection (selOf ["-O", "M.mstg"])) (Right (Just Opt1))
    , chk "parse-last-wins" (selOf ["-O0", "-O2", "M.mstg"]) (Right (Just Nothing))
    , chk "parse-O3-refused" (isLeft (parsePipeArgs ["-O3", "M.mstg"])) True
    , chk "parse-Ofast-refused" (isLeft (parsePipeArgs ["-Ofast", "M.mstg"])) True
    ]
  let prev0 = closeDriverPlan (job "-O0") two deps ["Prelude"]
      prev2 = closeDriverPlan (job "-O2") two deps ["Prelude"]
      untaggedLeak = prev0 >>= \c -> runIncrementalBuild (job "-O2") (Just c) two deps ["Prelude"]
      sameTier = prev2 >>= \c -> runIncrementalBuildTiered (job "-O2") (Just (TieredClosure BuildO2 c)) two deps ["Prelude"]
      crossTier = prev0 >>= \c -> runIncrementalBuildTiered (job "-O2") (Just (TieredClosure BuildO0 c)) two deps ["Prelude"]
      badTier = runIncrementalBuild (job "-O3") Nothing two deps ["Prelude"]
  rs2 <- sequence
    [ chk "drv-untagged-no-leak" (fmap shape untaggedLeak) (Right (0, BuildO2, 2))
    , chk "drv-same-tier-hits" (fmap shape sameTier) (Right (2, BuildO2, 0))
    , chk "drv-cross-tier-rebuilds" (fmap shape crossTier) (Right (0, BuildO2, 2))
    , chk "drv-bad-tier-cli" (either ddStage (const "") badTier) "cli"
    , chk "drv-selfchecks" (all sciPassed driverIncrementalBuildOptTierSelfCheck && length driverIncrementalBuildOptTierSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck) True
    , chk "drv-verify-tiered-ok" (case (sameTier, prev2) of (Right b, Right c) -> verifyIncrementalBuildTiered b (job "-O2") (Just (TieredClosure BuildO2 c)) two deps ["Prelude"]; _ -> Left "x") (Right ())
    , chk "drv-verify-forged-tier" (case (sameTier, prev2) of (Right b, Right c) -> verifyIncrementalBuildTiered b { ibOptTier = BuildO0 } (job "-O2") (Just (TieredClosure BuildO2 c)) two deps ["Prelude"]; _ -> Left "x") (Left "build: stale opt tier")
    , chk "drv-receipt-tags-tier" (fmap (isPrefixOf' " opt=-O2") (fmap ibReceipt sameTier)) (Right True)
    ]
  let allr = rs ++ rs2
  putStrLn ("assertions: " ++ show (length allr) ++ " failures: " ++ show (length (filter not allr)))
  if all not allr || null allr then exitFailure else pure ()
  where isPrefixOf' n h = reverse (take (length n) (reverse h)) == n
"""
class OptTierTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.mkdtemp(prefix="w278s6d-", dir="/tmp")
        main = Path(cls.tmp) / "Main.hs"; main.write_text(PROBE, encoding="utf-8")
        inc = [f"-i{REPO}/native-hs/{d}" for d in ("ghcd", "driver", "mstg", "jstg", "declscc", "clr")]
        cmd = [ghc, "--make", *STRICT, "-threaded", "-hide-all-packages",
               "-package", "base", "-package", "bytestring", "-package", "containers",
               "-package", "unix", "-package", "directory", "-package", "filepath", "-package", "array",
               *inc, str(main), "-outputdir", cls.tmp + "/obj", "-o", cls.tmp + "/probe"]
        b = subprocess.run(cmd, capture_output=True, text=True, timeout=600, cwd=str(REPO))
        if b.returncode: raise AssertionError(b.stderr[-4000:] + b.stdout[-1000:])
        r = subprocess.run([cls.tmp + "/probe"], capture_output=True, text=True, timeout=180)
        cls.out = r.stdout + r.stderr
        if r.returncode or "failures: 0" not in r.stdout: raise AssertionError(cls.out[-4000:])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def _ok(self, names) -> None:
        for n in names: self.assertIn(f"{n} True", self.out)
    def test_positive_tiers_and_keys(self) -> None:
        self._ok(("keys-distinct", "keys-deterministic", "hit-same-tier", "probe-same-tier",
                  "dag-same-tier", "parse-O0", "parse-O1", "parse-O2", "parse-bare-O",
                  "parse-last-wins", "drv-same-tier-hits", "drv-selfchecks",
                  "drv-verify-tiered-ok", "drv-receipt-tags-tier"))
    def test_negative_no_leak_and_refusals(self) -> None:
        self._ok(("miss-cross-tier", "probe-cross-tier", "dag-cross-tier", "parse-O3-refused",
                  "parse-Ofast-refused", "drv-untagged-no-leak", "drv-cross-tier-rebuilds",
                  "drv-bad-tier-cli", "drv-verify-forged-tier"))
        self.assertNotIn("False", self.out.split("assertions:")[0])
    def test_guards_present(self) -> None:
        self.assertIn("Note [Opt-tier CAS isolation]", PIPE.read_text(encoding="utf-8"))
        self.assertIn("cfOptLevel = optTierLevel tier", PIPE.read_text(encoding="utf-8"))
        self.assertIn("Note [Unified driver incremental opt tiers]", DRV.read_text(encoding="utf-8"))
        self.assertIn("build: stale opt tier", DRV.read_text(encoding="utf-8"))
        self.assertEqual(len(re.findall(r"assertions: (\d+)", self.out)), 1)
if __name__ == "__main__": unittest.main()
