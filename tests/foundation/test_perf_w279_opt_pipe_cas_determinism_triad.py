#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w279-s6d: UnifiedMstgPhasePipe --opt-O2 --emit-bmstg determinism.
Regression: ``--opt-O<n>`` refused as unknown flag; tier-blind
fingerprints (``cfOptLevel = 0``) key CAS without the tier.
Positive (+): ``entry = 40 + 2`` at -O0/--opt-O0 and -O2/--opt-O2 is
bit-identical across runs per tier, O2 != O0, -O2 parity, epoch+DAG
.pkg-cas keys tier-distinct yet repeat-stable. Negative (-): bad
tier/truncated/bad-magic refuse closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"; FMT = ROOT / "native-hs/mstg/PkgCasFormat.hs"
BIN = ROOT / ".build/w279-s6d/bin/w279-pipe"; OBJ = ROOT / ".build/w279-s6d/obj"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetBinaryMode, stderr, stdout)
import MstgAst
import MstgCodec (freezeBinary)
import PkgCasFormat (pkgCasOptLevelTag)
import PkgCasWriter (CasDagPlan (..), mkCasFingerprint)
import UnifiedMstgPhasePipe
g :: String -> MstgIdent
g n = MstgIdent (Just "test") (Just "W279") "v" n Nothing Nothing
intR :: MstgRep
intR = MstgRep "int"
fixture :: MstgModule
fixture = MstgModule "test" "W279" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (g "entry") [intR] (Just False))
    (MThunk (MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "40"),
      MLitArg (NumberLit "int" "2")] [intR] Nothing))]]
failWith :: String -> IO a
failWith m = hPutStrLn stderr m >> exitFailure
main :: IO ()
main = do
  hSetBinaryMode stdout True; args <- getArgs
  case args of
    ["--produce"] -> BS.hPut stdout (freezeBinary fixture)
    _ -> pipe args
pipe :: [String] -> IO ()
pipe args = do
  (spo, paths) <- either failWith return (parseStagePipeArgs args)
  if not (null paths) then failWith "w279: unexpected paths" else return ()
  tier <- case optTierOfSelection (poOptSel (spoPipeOpts spo)) of
    Just t -> return t; Nothing -> failWith "w279: custom selection"
  mm <- either failWith return =<< readBmstgStdinChecked
  let sel = case poOptSel (spoPipeOpts spo) of Just s -> s; Nothing -> Nothing
  opt <- either failWith return (runMstgOptPhase jvm25Profile sel mm)
  let fp = mkCasFingerprint "c279" "r279" "g279"
      epoch = casEpochKeyOpt fp "jvm25" tier opt
  plans <- either failWith return (casDagPlanModulesOpt fp "jvm25" tier [opt])
  dag <- case plans of
    [p] -> return (cdpKeyHex (cdmpPlan p)); _ -> failWith "w279: plan shape"
  hPutStrLn stderr ("EPOCH=" ++ epoch ++ " DAG=" ++ dag ++ " TIER="
    ++ optTierName tier ++ " TAG="
    ++ BSC.unpack (BS.take 3 (pkgCasOptLevelTag (optTierLevel tier))))
  if spoDumpBinary spo then writeBmstgStdoutBytes (encodeBmstgBytes opt)
    else failWith "w279: want --emit-bmstg"
'''
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc")]
PKGS = sum([["-package", p] for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array")], [])
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]


def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))


class W279OptPipeCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w279-s6d-"))
        src = cls.tmp / "W279Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        OBJ.mkdir(parents=True, exist_ok=True); BIN.parent.mkdir(parents=True, exist_ok=True)
        stale = (not BIN.is_file() or BIN.stat().st_mtime <
                 max(src.stat().st_mtime, PIPE.stat().st_mtime, FMT.stat().st_mtime))
        if stale:
            r = run([ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts", *PKGS,
                     *INCS, "-main-is", "Main", str(src),
                     "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
            assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
        r = run([str(BIN), "--produce"], timeout=120)
        assert r.returncode == 0 and r.stdout[:5] == b"BMSTG", r.stderr[-500:]
        cls.raw = r.stdout

    def pipe(self, args, data=None):
        r = run([str(BIN), *args], data=self.raw if data is None else data, timeout=300)
        keys = {}
        for tok in r.stderr.decode(errors="ignore").split():
            if "=" in tok:
                k, v = tok.split("=", 1); keys[k] = v
        return r, keys

    def refused(self, args, data=None):
        r, _ = self.pipe(args, data)
        self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)

    def test_regression_surface_wired(self):
        for src, needles in ((PIPE, ("--opt-O", "pkgCasOptLevelTag")),
                             (FMT, ("pkgCasOptLevelTag", "pkgCasSchemaTag"))):
            text = src.read_text(encoding="utf-8")
            for needle in needles: self.assertIn(needle, text, (src.name, needle))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_deterministic_and_tier_distinct(self):
        runs = {}
        for lvl in ("--opt-O0", "-O0", "--opt-O2", "-O2"):
            outs = []
            for _ in range(2):
                r, keys = self.pipe(["--from-mstg", "-", lvl, "--emit-bmstg", "-"])
                self.assertEqual(r.returncode, 0, (lvl, r.stderr[-800:]))
                self.assertEqual(r.stdout[:5], b"BMSTG")
                outs.append((r.stdout, keys))
            self.assertEqual(outs[0][0], outs[1][0], lvl + " bytes repeat")
            self.assertEqual(outs[0][1], outs[1][1], lvl + " keys repeat")
            runs[lvl] = outs[0]
        for spell in ("--opt-O0", "--opt-O2"):  # spelling parity with -O<n>
            short = "-" + spell[-2:]
            self.assertEqual(runs[spell], runs[short])
        self.assertNotEqual(runs["--opt-O0"][0], runs["--opt-O2"][0])  # O2 folds
        for key in ("EPOCH", "DAG"):
            self.assertNotEqual(runs["--opt-O0"][1][key], runs["--opt-O2"][1][key], key)
            self.assertEqual(len(runs["--opt-O2"][1][key]), 64, key)

    def test_negative_fail_closed(self):
        for lvl in ("--opt-O3", "--opt-Ox", "-O3"):
            self.refused(["--from-mstg", "-", lvl, "--emit-bmstg", "-"])
        bad = ["--from-mstg", "-", "--opt-O2", "--emit-bmstg", "-"]
        self.refused(bad, data=self.raw[:8])
        self.refused(bad, data=b"XXXXX" + self.raw[5:])


if __name__ == "__main__":
    unittest.main()
