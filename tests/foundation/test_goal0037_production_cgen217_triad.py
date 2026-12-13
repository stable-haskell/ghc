#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 cgen217: canonical void->void checked-C signature triad.
Regression: ccall unsafe "test" main :: IO () (pinned rts/T22012.hs)
needs void->void; pre-fix both stages refused it (1..8 floor).
Positive (+): void->void parses to zero params in both
CheckedCompanion.validSignature and parseCheckedCBinding, lowering the
state-token-only call emits invokeCheckedC with void->void; 1-, 2- and
8-parameter (->void) signatures work. Negative (-): ->void, 8-param
with no ->void suffix, mixed/upper/spaced/non-void/float/9-param/empty
refuse in both stages; extra arg, missing token, non-void reps, safe
twin, wrong lane refuse in lowering. Env-named index loadBinding over
the exact GHC_SRC pinned .c (hash-matched) is exact; tampered refuses."""
from __future__ import annotations
import glob, hashlib, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = r"""
module Main (main) where
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import GHC.Driver.CheckedCompanion (loadBinding, validSignature)
import JvmProductionLower (CheckedCBinding (..), lowerProductionArchiveWithCheckedC, parseCheckedCBinding)
import MstgAst
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
sha64 :: String; sha64 = replicate 64 'a'
unitName, moduleName :: String; unitName = "main"; moduleName = "Cgen217Check"
top :: String -> MstgIdent; top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent; loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent; soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
sId :: MstgIdent; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder; b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB :: MstgBinder; stB = b "s" ["void"] 3
lit41 :: MstgExpr; lit41 = MLit (NumberLit "int" "41")
mkMod :: String -> String -> [MstgArg] -> [String] -> MstgModule
mkMod safety label args resReps = MstgModule { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = [], mstgDataCons = [], mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [entryBind]] }
  where
    scrut = MOp (MForeignStatic "ccall" safety label True) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 0) [MstgAlt (MDataAlt soloCon) [] lit41]
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False)) (MClosure "reentrant" "dont-care" [] [stB] caseBody (Just [MstgRep "int"]) Nothing)
runWith :: CheckedCBinding -> MstgModule -> Either String [(String, BS.ByteString)]; runWith ccb m = case lowerProductionArchiveWithCheckedC (Just ccb) [] [m] of
  Left why -> Left why
  Right (classes, _) -> Right classes
hasUtf8 :: String -> [(String, BS.ByteString)] -> Bool; hasUtf8 needle classes = map (fromIntegral . ord :: Char -> Word8) needle `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) classes
bindingFor :: String -> String -> Either String CheckedCBinding; bindingFor sym sig = parseCheckedCBinding (sha64 ++ ":" ++ sym ++ ":" ++ sig)
sigs :: [String]; sigs = ["void->void", "int32->void", "int64,int32->void", "int8,int16,int32,int64,int8,int16,int32,int64->void", "->void", "int8,int16,int32,int64,int8,int16,int32,int64", "void,int32->void", "int32,void->void", "void->int32", "Void->void", "void ->void", "void->void ", "float->void", "int64,int64,int64,int64,int64,int64,int64,int64,int64->void", ""]
printSig :: String -> IO ()
printSig sig = putStrLn ("sig " ++ show sig ++ " companion=" ++ show (validSignature sig) ++ " parse=" ++ parseDesc)
  where parseDesc = case bindingFor "test" sig of
          Right ccb -> show (length (ccbParams ccb))
          Left _ -> "LEFT"
type LowerCase = (String, String, String, String, [MstgArg], [String], [String])
zeroNeedles, oneNeedles :: [String]; zeroNeedles = [sha64, "test", "void->void", "ghcjvm/rts/MallocOps", "invokeCheckedC", "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"]; oneNeedles = [sha64, "test1", "int32->void", "invokeCheckedC"]
lowerCase :: LowerCase -> IO (); lowerCase (label, sym, sig, safety, cargs, reps, needles) = case bindingFor sym sig of
  Left why -> putStrLn ("lower-left " ++ label ++ " parse: " ++ why)
  Right ccb -> case runWith ccb (mkMod safety sym cargs reps) of
    Left why -> putStrLn ("lower-left " ++ label ++ ": " ++ why)
    Right classes -> putStrLn ("lower-ok " ++ label ++ " needles=" ++ show (all (`hasUtf8` classes) needles))
lowerCases :: [LowerCase]; lowerCases = [ ("zero", "test", "void->void", "unsafe", [MVarArg sId], [], zeroNeedles)
  , ("one", "test1", "int32->void", "unsafe", [MLitArg (NumberLit "int32" "7"), MVarArg sId], [], oneNeedles)
  , ("extra", "test", "void->void", "unsafe", [MLitArg (NumberLit "int32" "7"), MVarArg sId], [], [])
  , ("notoken", "test", "void->void", "unsafe", [], [], []), ("nonvoid", "test", "void->void", "unsafe", [MVarArg sId], ["int32"], [])
  , ("safe", "test", "void->void", "safe", [MVarArg sId], [], []), ("wronglane", "test1", "int32->void", "unsafe", [MLitArg (NumberLit "int64" "7"), MVarArg sId], [], []) ]
main :: IO (); main = do
  cli <- getArgs
  case cli of
    ["load", path] -> loadBinding path >>= \v -> putStrLn (case v of Right x -> "RIGHT " ++ x; Left e -> "LEFT " ++ e)
    [] -> mapM_ printSig sigs >> mapM_ lowerCase lowerCases
    _ -> hPutStrLn stderr "usage: probe [load <file.c>]" >> exitFailure
"""
SIG8 = ",".join(["int8", "int16", "int32", "int64"] * 2)
SIGS_OK = {"void->void": 0, "int32->void": 1, "int64,int32->void": 2, SIG8 + "->void": 8}
SIGS_BAD = ["->void", SIG8, "void,int32->void", "int32,void->void", "void->int32", "Void->void", "void ->void", "void->void ", "float->void", ",".join(["int64"] * 9) + "->void", ""]
def find_index():
    env = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
    if env: return Path(env) if Path(env).is_file() else None
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
def find_c_source(name, want):
    ghc_src = os.environ.get("GHC_SRC", "")
    roots = [Path(ghc_src) / "testsuite"] if ghc_src else []
    cands = sorted(p for r in roots for p in r.rglob(name)) if roots else [Path(p) for p in sorted(glob.glob(f"/nix/store/*raw-src/testsuite/**/{name}", recursive=True))]
    return next((p for p in cands if p.is_file() and hashlib.sha256(p.read_bytes()).hexdigest() == want), None)
class Cgen217TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no host ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-cgen217-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        includes = [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "mstg", "driver", "jstg", "ghcd")]
        cmd = [ghc, "--make", "-O0", "-outputdir", ".", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-cpp", *includes, "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=900, capture_output=True, text=True)
        if res.returncode != 0: raise AssertionError(f"probe build refused:\n{res.stderr[-4000:]}")
        cls.probe = cls.work / "probe"
        out = cls.run_probe([])
        if out.returncode != 0: raise AssertionError(f"probe crashed:\n{out.stdout}{out.stderr}")
        cls.lines = out.stdout.splitlines()
    @classmethod
    def run_probe(cls, argv, index=None):
        env = dict(os.environ); env["GHC_JVM_TEST_C_INDEX"] = str(index) if index else ""
        return subprocess.run([str(cls.probe), *[str(a) for a in argv]], cwd=cls.work, env=env, capture_output=True, text=True, timeout=300)
    def sig_line(self, sig, ok):
        want = f"sig {json.dumps(sig)} companion={'True' if ok else 'False'} parse={SIGS_OK[sig] if ok else 'LEFT'}"
        self.assertIn(want, self.lines)
    def test_source_grammar_sites_exact(self):
        comp = (ROOT / "native-hs/ghcd/GHC/Driver/CheckedCompanion.hs").read_text(encoding="utf-8")
        lower = (ROOT / "native-hs/mstg/JvmProductionLower.hs").read_text(encoding="utf-8")
        self.assertIn('paramsPart == "void"', comp); self.assertIn('["void", ">void"] -> Right []', lower)
        self.assertNotIn("length actual >= 1", lower); self.assertIn("length actual <= 8", lower)
    def test_regression_void_to_void_both_stages_zero_args(self):
        self.sig_line("void->void", True); self.assertIn("lower-ok zero needles=True", self.lines)
    def test_positive_existing_arities_unchanged(self):
        for sig in SIGS_OK: self.sig_line(sig, True)
        self.assertIn("lower-ok one needles=True", self.lines)
    def test_negative_sig_grammar_refusals_both_stages(self):
        for sig in SIGS_BAD: self.sig_line(sig, False)
    def test_negative_lowering_refusals(self):
        for label in ("extra", "notoken", "nonvoid", "safe", "wronglane"):
            self.assertTrue(any(l.startswith(f"lower-left {label}") for l in self.lines), label)
    def test_checkedcompanion_loadbinding_void_when_provisioned(self):
        index = find_index()
        if index is None: raise unittest.SkipTest("no provisioned C index (set GHC_JVM_TEST_C_INDEX to an existing manifest)")
        doc = json.loads(index.read_text(encoding="utf-8"))
        libs = [x for x in doc["libraries"] if "void->void" in x["symbols"].values()]
        if not libs: raise unittest.SkipTest("provisioned index has no void->void library yet (nix slice pending)")
        lib = libs[0]; sym = next(s for s, v in lib["symbols"].items() if v == "void->void")
        c_name = next(n for n in lib["sources"] if n.endswith(".c"))
        src = find_c_source(c_name, lib["sources"][c_name])
        if src is None: raise unittest.SkipTest(f"pinned source {c_name} hash-matching not found under exact GHC_SRC tree")
        for name in lib["sources"]:
            target = self.work / name
            if target.exists() or target.is_symlink(): target.unlink()
            member = src if name == c_name else src.parent / name
            if not member.is_file(): raise unittest.SkipTest(f"pinned source {name} missing beside {c_name}")
            os.symlink(member, target)
        res = self.run_probe(["load", c_name], index=index)
        self.assertEqual(res.stdout.strip(), f"RIGHT {lib['sha256']}:{sym}:void->void", res.stdout + res.stderr)
        (self.work / c_name).unlink(); (self.work / c_name).write_bytes(b"tampered\n")
        self.assertTrue(self.run_probe(["load", c_name], index=index).stdout.startswith("LEFT "))
if __name__ == "__main__": unittest.main()
