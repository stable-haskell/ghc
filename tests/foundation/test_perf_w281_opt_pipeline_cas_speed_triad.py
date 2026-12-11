#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s6d): CAS incremental reuse at -O2.

Regression: ``UnifiedMstgPhasePipe`` only had whole-module DAG keys
(``casProbeDagOpt``), so any upstream edit -- even a body-only one --
missed every dependent and forced full -O2 re-optimization downstream.
Fix: ``moduleSignatureBytes`` (binder identities/reps, closure arg
shapes, type/constructor/external tables; bodies stubbed) feeding
``planCasDagIface``-selective ``cas*SigDag*Opt`` keys; downstream
drivers reuse via ``DriverIncrementalBuild`` tiered closures.

Positive (+): downstream-only edit hits upstream (skips -O2);
unchanged batch all-hits. Negative (-): signature edit misses the
edited module plus transitive dependents only; body-only upstream
edit misses only itself; cross-tier probes miss; empty batch refuses;
forged reuse refuses in tiered verify.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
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
import System.Exit (exitFailure)
import DriverClosure (UnitKey (..), closeDriverPlan)
import DriverIncrementalBuild
import InTreeMstgPipeline
import MstgAst
import PkgCasWriter (CasFingerprint, mkCasFingerprint)
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))
import UnifiedMstgPhasePipe
chk :: Eq a => String -> a -> a -> IO Bool
chk n a b = do putStrLn (n ++ " " ++ show (a == b)); pure (a == b)
gid :: String -> String -> MstgIdent
gid m n = MstgIdent (Just "u") (Just m) "v" n Nothing Nothing
lit :: String -> MstgExpr
lit s = MLit (NumberLit "int" s)
bind :: String -> String -> String -> MstgBind
bind mdl n rep = MstgBind (MstgBinder (gid mdl n) [MstgRep rep] (Just True)) (MThunk (lit "1"))
libBody :: MstgModule
libBody = MstgModule "u" "LibA" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind "LibA" "f" "int"]]
libBody2, libSig :: MstgModule
libBody2 = libBody {mstgItems = [MBindGroup False [MstgBind (MstgBinder (gid "LibA" "f") [MstgRep "int"] (Just True)) (MThunk (lit "2"))]]}
libSig = libBody {mstgItems = [MBindGroup False [bind "LibA" "f" "ptr"]]}
mainM, mainEdited, other :: MstgModule
mainM = MstgModule "u" "Main" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (gid "Main" "main") [MstgRep "int"] (Just True)) (MThunk (MVar (gid "LibA" "f")))]]
mainEdited = mainM {mstgItems = [MBindGroup False [MstgBind (MstgBinder (gid "Main" "main") [MstgRep "int"] (Just True)) (MThunk (lit "9"))]]}
other = MstgModule "u" "Other" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind "Other" "o" "int"]]
fp :: CasFingerprint
fp = mkCasFingerprint "cc" "rts" "cg"
batch :: [MstgModule]
batch = [libBody, mainM, other]
missNames :: Either String ([MstgModule], CasStats) -> Either String [String]
missNames = fmap (map mstgName . fst)
main :: IO ()
main = do
  let stored = casStoreSigDagModulesOpt fp "jvm25" Opt2 emptyCasStore batch
      probeWith tier ms = stored >>= \s -> casProbeSigDagOpt fp "jvm25" tier s ms
      wholeWith ms = casStoreDagModulesOpt fp "jvm25" Opt2 emptyCasStore batch >>= \s -> casProbeDagOpt fp "jvm25" Opt2 s ms
  rs <- sequence
    [ chk "sig-body-stable" (moduleSignatureBytes libBody == moduleSignatureBytes libBody2) True
    , chk "sig-change-differs" (moduleSignatureBytes libSig /= moduleSignatureBytes libBody) True
    , chk "downstream-edit-upstream-hits" (missNames (probeWith Opt2 [libBody, mainEdited, other])) (Right ["Main"])
    , chk "body-edit-only-self-misses" (missNames (probeWith Opt2 [libBody2, mainM, other])) (Right ["LibA"])
    , chk "sig-edit-invalidates-dependents" (missNames (probeWith Opt2 [libSig, mainM, other])) (Right ["LibA", "Main"])
    , chk "unchanged-all-hit" (missNames (probeWith Opt2 batch)) (Right [])
    , chk "cross-tier-all-miss" (missNames (probeWith Opt0 batch)) (Right ["LibA", "Main", "Other"])
    , chk "whole-module-overinvalidates" (missNames (wholeWith [libBody2, mainM, other])) (Right ["LibA", "Main"])
    , chk "empty-batch-refused" (isLeft (probeWith Opt2 [])) True
    , chk "sig-selfcheck-nonempty" (not (null driverIncrementalBuildSigReuseSelfCheck)) True
    ]
  -- DriverIncrementalBuild tiered leg at -O2 (downstream vs signature edits).
  let two = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
      deps = [("Main", ["LibA"])]
      job = PlanCompileJob (CompilerJob BackendJvm ["-O2", "--make", "Foo.hs"])
      prev = closeDriverPlan job two deps ["Prelude"]
      tiered ins = prev >>= \c -> runIncrementalBuildTiered job (Just (TieredClosure BuildO2 c)) ins deps ["Prelude"]
      shape b = (map ukModule (ibReused b), maybe 0 (length . laModules . deArtifact) (ibEmitted b), ibOptTier b)
      downEdit = tiered [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
      sigEdit = tiered [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
  rs2 <- sequence
    [ chk "drv-downstream-edit-reuses-upstream" (fmap shape downEdit) (Right (["LibA"], 1, BuildO2))
    , chk "drv-signature-edit-invalidates-dependent" (fmap shape sigEdit) (Right ([], 2, BuildO2))
    , chk "drv-sig-reuse-selfchecks" (all sciPassed driverIncrementalBuildSigReuseSelfCheck) True
    , chk "drv-forged-reuse-refused" (case (downEdit, prev) of
        (Right b, Right c) -> verifyIncrementalBuildTiered b {ibReused = [UnitKey "Ghost" "0" "0"]} job (Just (TieredClosure BuildO2 c)) [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]] deps ["Prelude"]
        _ -> Left "x") (Left "build: reused unit not in previous closure")
    ]
  let allr = rs ++ rs2
  putStrLn ("assertions: " ++ show (length allr) ++ " failures: " ++ show (length (filter not allr)))
  if all not allr || null allr then exitFailure else pure ()
"""
class W281OptPipelineCasSpeedTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.mkdtemp(prefix="w281s6d-", dir="/tmp")
        main = Path(cls.tmp) / "Main.hs"; main.write_text(PROBE, encoding="utf-8")
        inc = [f"-i{REPO}/native-hs/{d}" for d in ("ghcd", "driver", "mstg", "jstg", "declscc", "clr", "codegen", "llvm", "wasmgc")] + [f"-i{REPO}/frontend/src"]
        cmd = [ghc, "--make", *STRICT, "-threaded", "-hide-all-packages",
               "-package", "base", "-package", "bytestring", "-package", "containers",
               "-package", "unix", "-package", "directory", "-package", "filepath", "-package", "array",
               "-package", "ghc", "-package", "ghc-boot", "-package", "time",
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
    def test_positive_reuse_skips_reopt(self) -> None:
        self._ok(("sig-body-stable", "downstream-edit-upstream-hits", "body-edit-only-self-misses",
                  "unchanged-all-hit", "drv-downstream-edit-reuses-upstream", "drv-sig-reuse-selfchecks"))
    def test_negative_invalidation_and_refusals(self) -> None:
        self._ok(("sig-change-differs", "sig-edit-invalidates-dependents", "cross-tier-all-miss",
                  "whole-module-overinvalidates", "empty-batch-refused",
                  "drv-signature-edit-invalidates-dependent", "drv-forged-reuse-refused"))
        self.assertNotIn("False", self.out.split("assertions:")[0])
    def test_guards_present(self) -> None:
        self.assertIn("moduleSignatureBytes", PIPE.read_text(encoding="utf-8"))
        self.assertIn("casProbeSigDagOpt", PIPE.read_text(encoding="utf-8"))
        self.assertIn("driverIncrementalBuildSigReuseSelfCheck", DRV.read_text(encoding="utf-8"))
        self.assertEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()) <= 145, True)
if __name__ == "__main__": unittest.main()
